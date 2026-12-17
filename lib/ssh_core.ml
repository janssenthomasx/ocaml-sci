(* ssh_core.ml -- pure SSH transport core (U0)
   Pure OCaml SSH transport core: RFC 4251 wire types, RFC 4253 binary
   packet protocol + KEXINIT, RFC 8731 curve25519-sha256 exchange-hash /
   key-derivation construction, host-key blob parsing + fingerprint.
   No IO, no RNG, no crypto primitives: SHA-256 / X25519 / AES-GCM are
   injected by the caller.  In ocaml-sci, lib/tls_server.mli already
   exports sha256, x25519 and aes_gcm_encrypt/decrypt; ed25519
   sign/verify is module-private in tls_server.ml and would need an
   export added at merge time.  Do not duplicate primitives.

   sci alignment (sa_std/crypto/ssh.sai, src/runtime/sa_ssh{,_server}.zig):
   status codes 0 ok, 1 invalid, 2 bad handle, 3 not found,
   4 access denied, 5 nomem, 6 io, 7 net, 8 unsupported, 9 truncated
   (hostkey_fingerprint cap too small).  This module returns [error]
   variants; [status_of_error] maps to those codes. *)

type error =
  | Invalid of string        (* -> 1 *)
  | Bad_handle               (* -> 2, caller-side handle tables *)
  | Not_found                (* -> 3, e.g. sftp_stat miss *)
  | Access_denied            (* -> 4, auth failure *)
  | Io of string             (* -> 6 *)
  | Net of string            (* -> 7, connect/handshake/kex failure *)
  | Unsupported of string    (* -> 8, no mutually acceptable algorithm *)
  | Truncated                (* -> 9, out buffer cap too small *)

let status_of_error = function
  | Invalid _ -> 1 | Bad_handle -> 2 | Not_found -> 3
  | Access_denied -> 4 | Io _ -> 6 | Net _ -> 7
  | Unsupported _ -> 8 | Truncated -> 9

type 'a res = ('a, error) result
let ok x = Ok x
let err e = Error e
let ( let* ) r f = match r with Ok x -> f x | Error _ as e -> e

(* ---------- RFC 4251 wire types ---------- *)

let put_u32 b n =
  Buffer.add_char b (Char.chr ((n lsr 24) land 0xff));
  Buffer.add_char b (Char.chr ((n lsr 16) land 0xff));
  Buffer.add_char b (Char.chr ((n lsr 8) land 0xff));
  Buffer.add_char b (Char.chr (n land 0xff))

let u32_to_string n = let b = Buffer.create 4 in put_u32 b n; Buffer.contents b

let put_string b s = put_u32 b (String.length s); Buffer.add_string b s
let string_to_wire s = let b = Buffer.create (4 + String.length s) in
  put_string b s; Buffer.contents b

let put_boolean b v = Buffer.add_char b (if v then '\001' else '\000')

let put_name_list b names = put_string b (String.concat "," names)

(* mpint: two's complement, minimal; 0 = empty string.  Only the
   non-negative case is needed (shared secret K, RSA/ECDSA integers). *)
let mpint_of_bytes_be s =
  let i = ref 0 in
  while !i < String.length s && s.[!i] = '\000' do incr i done;
  if !i = String.length s then ""
  else
    let body = String.sub s !i (String.length s - !i) in
    if Char.code body.[0] land 0x80 <> 0 then "\000" ^ body else body

let put_mpint b bytes_be = put_string b (mpint_of_bytes_be bytes_be)

type reader = { buf : string; mutable pos : int }
let reader s = { buf = s; pos = 0 }
let remaining r = String.length r.buf - r.pos
let at_end r = remaining r = 0

let get_bytes r n =
  if n < 0 || n > remaining r then err (Invalid "short read")
  else begin
    let s = String.sub r.buf r.pos n in
    r.pos <- r.pos + n; ok s
  end

let get_u8 r =
  let* s = get_bytes r 1 in ok (Char.code s.[0])

let get_u32 r =
  let* s = get_bytes r 4 in
  ok ((Char.code s.[0] lsl 24) lor (Char.code s.[1] lsl 16)
      lor (Char.code s.[2] lsl 8) lor Char.code s.[3])

let get_string r =
  let* n = get_u32 r in
  (* n is a 31-bit-ish OCaml int on 64-bit; still cap to stop a hostile
     length prefix from forcing huge allocations downstream. *)
  if n > 1_048_576 then err (Invalid "string too large") else get_bytes r n

let get_boolean r = let* n = get_u8 r in ok (n <> 0)

let get_name_list r =
  let* s = get_string r in
  ok (if s = "" then [] else String.split_on_char ',' s)

let expect_end r =
  if at_end r then ok () else err (Invalid "trailing bytes")

(* ---------- identification string (RFC 4253 sec.4.2) ---------- *)
(* "SSH-2.0-<software>[ <comments>]\r\n"; lines before it that do not
   start with "SSH-" are server banner lines and must be skipped
   (each <= 255 chars incl CRLF).  V_C / V_S for the exchange hash are
   the line WITHOUT trailing CR/LF. *)

let our_version = "SSH-2.0-ocaml-sci"

let parse_version_line line =
  let n = String.length line in
  let line =
    if n >= 2 && String.sub line (n - 2) 2 = "\r\n" then String.sub line 0 (n - 2)
    else if n >= 1 && line.[n - 1] = '\n' then String.sub line 0 (n - 1)
    else line
  in
  if String.length line > 255 then err (Net "version line too long")
  else if String.length line < 8 || String.sub line 0 4 <> "SSH-"
  then err (Net "not an SSH version line")
  else if String.sub line 4 4 <> "2.0-"
       && not (String.length line >= 9 && String.sub line 4 5 = "1.99-")
  then err (Unsupported ("SSH protocol version " ^ String.sub line 4 3))
  else ok line

(* ---------- binary packet protocol (RFC 4253 sec.6) ---------- *)
(* uint32 packet_length | byte padding_length | payload | padding | MAC
   packet_length counts everything after itself except MAC.
   (packet_length + 4) must be a multiple of max(8, cipher block size);
   padding_length >= 4; total packet >= 16 bytes.  Before NEWKEYS the
   "cipher" is none: block 8, no MAC. *)

let max_packet_length = 35000 (* RFC 4253 sec.6.1: must accept >= 32768 payload+overhead; cap ours *)

let padding_length ~block_size ~payload_len =
  let block = max 8 block_size in
  let base = 4 + 1 + payload_len in
  let rem = base mod block in
  let pad = if rem = 0 then 0 else block - rem in
  if pad < 4 then pad + block else pad

(* [padding] is caller-supplied randomness of exactly the computed
   length (inject RNG; tests pass zeroes).  Returns the full wire
   packet WITHOUT MAC/tag -- the cipher layer appends it. *)
let encode_packet ~block_size ~padding payload =
  let plen = String.length payload in
  if plen = 0 then err (Invalid "empty payload")
  else
    let pad = padding_length ~block_size ~payload_len:plen in
    if String.length padding <> pad then err (Invalid "padding length")
    else begin
      let b = Buffer.create (4 + 1 + plen + pad) in
      put_u32 b (1 + plen + pad);
      Buffer.add_char b (Char.chr pad);
      Buffer.add_string b payload;
      Buffer.add_string b padding;
      ok (Buffer.contents b)
    end

(* Decode one packet from the front of [s] (already decrypted, MAC/tag
   already stripped+verified by the cipher layer).  Returns payload
   and bytes consumed, so a stream buffer can loop. *)
let decode_packet ~block_size s =
  let block = max 8 block_size in
  if String.length s < 4 then err (Invalid "short packet header")
  else begin
    let r = reader s in
    let* packet_length = get_u32 r in
    if packet_length < 1 + 4 || packet_length > max_packet_length
    then err (Net "bad packet_length")
    else if (packet_length + 4) mod block <> 0
    then err (Net "packet not block aligned")
    else if String.length s < 4 + packet_length
    then err (Invalid "incomplete packet") (* caller: read more *)
    else
      let* pad = get_u8 r in
      if pad < 4 || pad >= packet_length
      then err (Net "bad padding_length")
      else
        let payload_len = packet_length - 1 - pad in
        if payload_len < 1 then err (Net "empty payload")
        else
          let* payload = get_bytes r payload_len in
          let* _padding = get_bytes r pad in
          ok (payload, 4 + packet_length)
  end

(* ---------- message numbers (RFC 4253/4252/4254) ---------- *)
let msg_disconnect = 1
let msg_ignore = 2
let msg_unimplemented = 3
let msg_debug = 4
let msg_service_request = 5
let msg_service_accept = 6
let msg_kexinit = 20
let msg_newkeys = 21
let msg_kex_ecdh_init = 30   (* curve25519-sha256, RFC 8731 *)
let msg_kex_ecdh_reply = 31

(* ---------- KEXINIT (RFC 4253 sec.7.1) ---------- *)

type kexinit = {
  cookie : string;                    (* 16 bytes *)
  kex_algorithms : string list;
  host_key_algorithms : string list;
  encryption_c2s : string list;
  encryption_s2c : string list;
  mac_c2s : string list;
  mac_s2c : string list;
  compression_c2s : string list;
  compression_s2c : string list;
  languages_c2s : string list;
  languages_s2c : string list;
  first_kex_packet_follows : bool;
}

(* Algorithm selection (U0 decision, see NOTES.md):
   kex  curve25519-sha256 (RFC 8731) plus the identical
        curve25519-sha256@libssh.org alias (same wire format, messages
        30/31, SHA-256 exchange hash) for peers that only offer it.
   host ssh-ed25519 first, then ecdsa-sha2-nistp256, rsa-sha2-256/512
        (verify-side only for client; server needs signing keys).
   enc  aes256-gcm@openssh.com preferred, aes128-gcm@openssh.com
        fallback (per-direction negotiation may mix them; key length
        follows the negotiated cipher per direction): reuses
        tls_server AES-GCM; SSH framing
        differs from TLS (packet_length sent in clear and used as AAD,
        12-byte IV = fixed part XOR invocation counter, 16-byte tag,
        no separate MAC).  chacha20-poly1305@openssh.com deferred: needs
        new ChaCha20+Poly1305 and encrypts the length field under a
        second key -- more new code, no reuse.  aes256-ctr+hmac-sha2-256
        is the fallback if a peer lacks GCM (needs AES-CTR+ETM framing).
   mac  for AEAD ciphers the negotiated MAC is ignored; still list
        hmac-sha2-256 so non-AEAD fallback negotiation can succeed.
   comp none only (zlib@openssh.com deferred; sci/libssh2 default off
        pre-auth anyway). *)
let default_kexinit ~cookie = {
  cookie;
  kex_algorithms = ["curve25519-sha256"; "curve25519-sha256@libssh.org"];
  host_key_algorithms =
    ["ssh-ed25519"; "ecdsa-sha2-nistp256"; "rsa-sha2-512"; "rsa-sha2-256"];
  encryption_c2s = ["aes256-gcm@openssh.com"; "aes128-gcm@openssh.com"];
  encryption_s2c = ["aes256-gcm@openssh.com"; "aes128-gcm@openssh.com"];
  mac_c2s = ["hmac-sha2-256"];
  mac_s2c = ["hmac-sha2-256"];
  compression_c2s = ["none"];
  compression_s2c = ["none"];
  languages_c2s = [];
  languages_s2c = [];
  first_kex_packet_follows = false;
}

let encode_kexinit k =
  if String.length k.cookie <> 16 then err (Invalid "cookie must be 16 bytes")
  else begin
    let b = Buffer.create 256 in
    Buffer.add_char b (Char.chr msg_kexinit);
    Buffer.add_string b k.cookie;
    List.iter (put_name_list b)
      [ k.kex_algorithms; k.host_key_algorithms;
        k.encryption_c2s; k.encryption_s2c;
        k.mac_c2s; k.mac_s2c;
        k.compression_c2s; k.compression_s2c;
        k.languages_c2s; k.languages_s2c ];
    put_boolean b k.first_kex_packet_follows;
    put_u32 b 0; (* reserved *)
    ok (Buffer.contents b)
  end

let decode_kexinit payload =
  let r = reader payload in
  let* msg = get_u8 r in
  if msg <> msg_kexinit then err (Net "not KEXINIT")
  else
    let* cookie = get_bytes r 16 in
    let* kex_algorithms = get_name_list r in
    let* host_key_algorithms = get_name_list r in
    let* encryption_c2s = get_name_list r in
    let* encryption_s2c = get_name_list r in
    let* mac_c2s = get_name_list r in
    let* mac_s2c = get_name_list r in
    let* compression_c2s = get_name_list r in
    let* compression_s2c = get_name_list r in
    let* languages_c2s = get_name_list r in
    let* languages_s2c = get_name_list r in
    let* first_kex_packet_follows = get_boolean r in
    let* _reserved = get_u32 r in
    let* () = expect_end r in
    ok { cookie; kex_algorithms; host_key_algorithms;
         encryption_c2s; encryption_s2c; mac_c2s; mac_s2c;
         compression_c2s; compression_s2c;
         languages_c2s; languages_s2c; first_kex_packet_follows }

(* Strict key exchange (OpenSSH PROTOCOL, Terrapin mitigation):
   pseudo-algorithms in the kex name-list, never negotiated.  The
   client advertises the -c name, the server the -s name; when both
   sides advertise, initial kex admits only KEXINIT/KEXDH/NEWKEYS
   (no ignore/debug/unimplemented/ext-info) and packet sequence
   numbers reset to zero after NEWKEYS. *)
let strict_kex_client = "kex-strict-c-v00@openssh.com"
let strict_kex_server = "kex-strict-s-v00@openssh.com"

let is_kex_pseudo a =
  a = strict_kex_client || a = strict_kex_server
  || a = "ext-info-c" || a = "ext-info-s"

(* RFC 4253 sec.7.1: chosen algorithm is the first on the CLIENT's
   name-list that is also on the server's.  Applies per category
   (encryption/mac/compression separately for c2s and s2c). *)
let negotiate ~client ~server =
  match
    List.find_opt
      (fun a -> (not (is_kex_pseudo a)) && List.mem a server)
      client
  with
  | Some a -> ok a
  | None -> err (Unsupported "no mutually acceptable algorithm")

type negotiated = {
  kex : string; host_key : string;
  enc_c2s : string; enc_s2c : string;
  mac_c2s : string; mac_s2c : string;
  comp_c2s : string; comp_s2c : string;
}

let negotiate_all ~client ~server =
  let* kex = negotiate ~client:client.kex_algorithms ~server:server.kex_algorithms in
  let* host_key = negotiate ~client:client.host_key_algorithms ~server:server.host_key_algorithms in
  let* enc_c2s = negotiate ~client:client.encryption_c2s ~server:server.encryption_c2s in
  let* enc_s2c = negotiate ~client:client.encryption_s2c ~server:server.encryption_s2c in
  let* mac_c2s = negotiate ~client:client.mac_c2s ~server:server.mac_c2s in
  let* mac_s2c = negotiate ~client:client.mac_s2c ~server:server.mac_s2c in
  let* comp_c2s = negotiate ~client:client.compression_c2s ~server:server.compression_c2s in
  let* comp_s2c = negotiate ~client:client.compression_s2c ~server:server.compression_s2c in
  ok { kex; host_key; enc_c2s; enc_s2c; mac_c2s; mac_s2c; comp_c2s; comp_s2c }

(* ---------- curve25519-sha256 (RFC 8731) ---------- *)
(* Client -> server: byte 30, string Q_C (32-byte X25519 public).
   Server -> client: byte 31, string K_S (host key blob),
                     string Q_S, string signature over H.
   K = X25519(priv, peer_pub); MUST reject all-zero K (small order).
   H = SHA256( string V_C, string V_S, string I_C, string I_S,
               string K_S, string Q_C, string Q_S, mpint K )
   I_C/I_S are the full KEXINIT payloads.  session_id = first H. *)

let encode_kex_ecdh_init q_c =
  if String.length q_c <> 32 then err (Invalid "Q_C must be 32 bytes")
  else begin
    let b = Buffer.create 37 in
    Buffer.add_char b (Char.chr msg_kex_ecdh_init);
    put_string b q_c;
    ok (Buffer.contents b)
  end

let decode_kex_ecdh_init payload =
  let r = reader payload in
  let* msg = get_u8 r in
  if msg <> msg_kex_ecdh_init then err (Net "not KEX_ECDH_INIT")
  else
    let* q_c = get_string r in
    let* () = expect_end r in
    if String.length q_c <> 32 then err (Net "bad Q_C length") else ok q_c

type kex_reply = { host_key_blob : string; q_s : string; signature : string }

let encode_kex_ecdh_reply r =
  let b = Buffer.create 256 in
  Buffer.add_char b (Char.chr msg_kex_ecdh_reply);
  put_string b r.host_key_blob;
  put_string b r.q_s;
  put_string b r.signature;
  Buffer.contents b

let decode_kex_ecdh_reply payload =
  let r = reader payload in
  let* msg = get_u8 r in
  if msg <> msg_kex_ecdh_reply then err (Net "not KEX_ECDH_REPLY")
  else
    let* host_key_blob = get_string r in
    let* q_s = get_string r in
    let* signature = get_string r in
    let* () = expect_end r in
    if String.length q_s <> 32 then err (Net "bad Q_S length")
    else ok { host_key_blob; q_s; signature }

let exchange_hash_input ~v_c ~v_s ~i_c ~i_s ~k_s ~q_c ~q_s ~k =
  let b = Buffer.create 512 in
  List.iter (put_string b) [v_c; v_s; i_c; i_s; k_s; q_c; q_s];
  put_mpint b k;
  Buffer.contents b

let is_all_zero s =
  let rec go i = i = String.length s || (s.[i] = '\000' && go (i + 1)) in
  go 0

(* Key derivation, RFC 4253 sec.7.2 with HASH = SHA-256:
   IV c2s = HASH(K||H||"A"||session_id), IV s2c "B",
   enc key c2s "C", s2c "D", MAC key c2s "E", s2c "F"
   (K as mpint).  Extend: K1=HASH(K||H||X||sid),
   K2=HASH(K||H||K1), K3=HASH(K||H||K1||K2), ... take prefix.
   For aes256-gcm: key 32 bytes, IV 12 bytes, no MAC key used. *)
let derive_key ~hash ~k ~h ~session_id ~letter ~len =
  let km = string_to_wire (mpint_of_bytes_be k) in
  let first =
    let b = Buffer.create 128 in
    Buffer.add_string b km; Buffer.add_string b h;
    Buffer.add_char b letter; Buffer.add_string b session_id;
    hash (Buffer.contents b)
  in
  let rec extend acc =
    if String.length acc >= len then String.sub acc 0 len
    else
      let b = Buffer.create 128 in
      Buffer.add_string b km; Buffer.add_string b h;
      Buffer.add_string b acc;
      extend (acc ^ hash (Buffer.contents b))
  in
  extend first

type transport_keys = {
  iv_c2s : string; iv_s2c : string;
  key_c2s : string; key_s2c : string;
  mac_c2s : string; mac_s2c : string;
}

let derive_transport_keys ~hash ~k ~h ~session_id ~key_len_c2s ~key_len_s2c
    ~iv_len ~mac_len =
  let d letter len = derive_key ~hash ~k ~h ~session_id ~letter ~len in
  { iv_c2s = d 'A' iv_len; iv_s2c = d 'B' iv_len;
    key_c2s = d 'C' key_len_c2s; key_s2c = d 'D' key_len_s2c;
    mac_c2s = d 'E' mac_len; mac_s2c = d 'F' mac_len }

(* ---------- host key blob + fingerprint ---------- *)
(* K_S = string algorithm || algorithm-specific fields, e.g.
   ssh-ed25519: string key(32); ecdsa-sha2-nistp256: string curve,
   string point; rsa-sha2-*: string e, string n (mpints).
   Signature blob = string algorithm || string signature.
   HOST KEY CHECKPOINTS (client): (1) blob algorithm must equal the
   negotiated host_key algorithm; (2) signature over H must verify
   under the key inside K_S -- this proves possession, NOT identity;
   (3) identity: compare SHA256(K_S) fingerprint against a pinned /
   known-hosts value BEFORE sending any auth secret.  sci/libssh2 does
   (1)+(2) inside handshake and exposes only the fingerprint via
   sa_std_ssh_hostkey_fingerprint; the caller decides trust.  Keep the
   same split: connect succeeds, fingerprint is queryable, auth is a
   separate call -- but document that auth before fingerprint check
   leaks the password to a MITM. *)

let host_key_algorithm blob =
  let r = reader blob in
  get_string r

let parse_signature_blob blob =
  let r = reader blob in
  let* alg = get_string r in
  let* sig_ = get_string r in
  let* () = expect_end r in
  ok (alg, sig_)

let b64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode s =
  let n = String.length s in
  let b = Buffer.create (((n + 2) / 3) * 4) in
  let rec go i =
    if i < n then begin
      let a = Char.code s.[i] in
      let b1 = if i + 1 < n then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code s.[i + 2] else 0 in
      Buffer.add_char b b64_alphabet.[a lsr 2];
      Buffer.add_char b b64_alphabet.[((a land 3) lsl 4) lor (b1 lsr 4)];
      Buffer.add_char b
        (if i + 1 < n then b64_alphabet.[((b1 land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char b (if i + 2 < n then b64_alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0; Buffer.contents b

(* sci semantics: base64(SHA256(K_S)) WITH '=' padding (44 chars),
   no "SHA256:" prefix (sa_ssh.zig hostkey_fingerprint).  OpenSSH
   strips padding and adds the prefix -- do not "fix" this. *)
let fingerprint ~hash host_key_blob = base64_encode (hash host_key_blob)

(* aes256-gcm@openssh.com parameters (RFC 5647 / OpenSSH PROTOCOL):
   key 32, IV 12 (invocation counter = low 64 bits incremented per
   packet), tag 16, packet_length in clear as AAD, no MAC.
   Padding alignment: send with block 16 (satisfies both 8- and
   16-alignment receivers); receive leniently with block 8.
   VERIFY against OpenSSH/libssh2 in interop test before merge. *)
let aes256_gcm_key_len = 32
let aes128_gcm_key_len = 16

(* Negotiated-cipher key length; None for anything we cannot do. *)
let gcm_key_len_of = function
  | "aes256-gcm@openssh.com" -> Some aes256_gcm_key_len
  | "aes128-gcm@openssh.com" -> Some aes128_gcm_key_len
  | _ -> None

let is_curve25519_kex = function
  | "curve25519-sha256" | "curve25519-sha256@libssh.org" -> true
  | _ -> false

let aes256_gcm_iv_len = 12
let aes256_gcm_tag_len = 16
let aes256_gcm_send_padding_block = 16
let aes256_gcm_recv_padding_block = 8

(* AEAD framing (RFC 5647 / OpenSSH): packet_length is cleartext AAD,
   so alignment applies to the encrypted body alone:
   packet_length (1 + payload + padding) must be a multiple of the
   cipher block size, NOT packet_length + 4.  OpenSSH rejects the
   latter with "padding error: need N block 16 mod 12". *)
let aead_padding_length ~block_size ~payload_len =
  let block = max 8 block_size in
  let rem = (1 + payload_len) mod block in
  let pad = if rem = 0 then 0 else block - rem in
  if pad < 4 then pad + block else pad

let encode_aead_packet ~block_size ~padding payload =
  let plen = String.length payload in
  if plen = 0 then err (Invalid "empty payload")
  else
    let pad = aead_padding_length ~block_size ~payload_len:plen in
    if String.length padding <> pad then err (Invalid "padding length")
    else begin
      let b = Buffer.create (4 + 1 + plen + pad) in
      put_u32 b (1 + plen + pad);
      Buffer.add_char b (Char.chr pad);
      Buffer.add_string b payload;
      Buffer.add_string b padding;
      ok (Buffer.contents b)
    end

(* Decode an AEAD body (padding_length||payload||padding); lenient on
   alignment so pre-fix peers still parse, strict on lengths. *)
let decode_aead_body body =
  if String.length body < 5 then err (Net "short aead body")
  else
    let pad = Char.code body.[0] in
    let payload_len = String.length body - 1 - pad in
    if pad < 4 || payload_len < 1 then err (Net "bad padding_length")
    else ok (String.sub body 1 payload_len)
