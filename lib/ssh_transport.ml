(* ssh_transport.ml -- SSH client+server transport/auth/channel layer
   on top of the pure
   Ssh_core codec (RFC 4251/4253/8731) with injected crypto primitives.

   Scope of this draft:
   - fd pump over a blocking Unix.file_descr (buffered reader, write-all,
     20s SO_RCVTIMEO/SNDTIMEO by default, matching sci/libssh2).
   - identification-string exchange (banner lines skipped, RFC 4253 4.2).
   - KEXINIT + negotiation, curve25519-sha256 (+@libssh.org alias) kex,
     ssh-ed25519 host key
     (client verifies signature over H; identity/fingerprint is the
     caller's decision, same split as sci), NEWKEYS both directions.
   - aes256/128-gcm@openssh.com record layer (RFC 5647): packet_length in
     clear as AAD, 12-byte IV with low-64 invocation counter, 16-byte
     tag, no MAC.  Send padding block 16, receive lenient block 8
     (Ssh_core constants; interop-verify before merge).
   - password + ed25519 publickey userauth (client + server
     callbacks), service request, unencrypted OpenSSH/PKCS8 key
     parsing.
   - one session channel exec: client capture (stdout/stderr split,
     exit-status, window adjust, 64MiB cap) and server exec-once
     (handler callback, window-respecting chunked output).
   - generic session channel + SFTP v3 client (read/write/stat).
   - disconnect/close, host-key fingerprint, TCP connect/listen helpers.
   - AEAD packet alignment is on packet_length alone (OpenSSH
     interop-verified); receive accepts the legacy form too.

   Strict-kex advertised and enforced pre-NEWKEYS (junk rejected,
   seq reset at NEWKEYS).  NOT here: rekey, ext-info advertisement,
   keyboard-interactive, encrypted/RSA/ECDSA keys, shell/pty/env
   effect (pty/env requests are accepted-and-ignored server-side,
   shell is refused), multiple simultaneous channels, compression,
   CTR/HMAC fallback cipher, agent/X11/tcpip channels.

   Error values are Ssh_core.error; Ssh_core.status_of_error maps to
   sci status codes.  The interp layer still owes sci's convergence
   rules (e.g. auth_password any failure -> 4, exec any failure -> 6);
   this layer returns precise errors on purpose. *)

module C = Ssh_core

let ( let* ) r f = match r with Ok x -> f x | Error _ as e -> e

type prims = {
  sha256 : string -> string;
  x25519 : scalar:string -> u:string -> string;
  aes_gcm_encrypt :
    key:string -> nonce:string -> aad:string -> string -> string * string;
  aes_gcm_decrypt :
    key:string ->
    nonce:string ->
    aad:string ->
    ciphertext:string ->
    tag:string ->
    string option;
  random_bytes : int -> string;
  ed25519_public_key : string -> string; (* seed(32) -> pub(32) *)
  ed25519_sign : seed:string -> string -> string; (* seed -> msg -> sig(64) *)
  ed25519_verify : pub:string -> string -> string -> bool;
  (* pub -> msg -> sig -> ok *)
}

type role = Client | Server

(* ---------- GCM record layer (pure given prims; unit-testable) ---------- *)

type cipher = { key : string; iv : string; mutable counter : int64 }
type cipher_state = Plain | Gcm of cipher

(* RFC 5647: IV is 12 bytes; the low 64 bits are an invocation counter
   incremented for every packet.  Initial IV comes from key derivation. *)
let nonce_of (c : cipher) : string =
  let b = Bytes.of_string c.iv in
  let rec add i carry =
    if i >= 4 && carry <> 0L then begin
      let v = Int64.add (Int64.of_int (Char.code (Bytes.get b i)))
                (Int64.logand carry 0xffL) in
      Bytes.set b i (Char.chr (Int64.to_int (Int64.logand v 0xffL)));
      add (i - 1) (Int64.add (Int64.shift_right_logical carry 8)
                     (Int64.shift_right_logical v 8))
    end
  in
  add 11 c.counter;
  Bytes.to_string b

(* Seal one payload into a full wire packet:
   uint32 packet_length (clear, AAD) || GCM(padding_length||payload||pad) || tag *)
let gcm_seal (p : prims) (c : cipher) (payload : string) : string C.res =
  let pad_len =
    C.aead_padding_length ~block_size:C.aes256_gcm_send_padding_block
      ~payload_len:(String.length payload)
  in
  let* plain =
    C.encode_aead_packet ~block_size:C.aes256_gcm_send_padding_block
      ~padding:(p.random_bytes pad_len) payload
  in
  let len_str = String.sub plain 0 4 in
  let body = String.sub plain 4 (String.length plain - 4) in
  let ct, tag =
    p.aes_gcm_encrypt ~key:c.key ~nonce:(nonce_of c) ~aad:len_str body
  in
  c.counter <- Int64.succ c.counter;
  C.ok (len_str ^ ct ^ tag)

(* Open one wire packet whose 4-byte length prefix is [len_str];
   [ct] is packet_length bytes, [tag] 16 bytes. *)
let gcm_open (p : prims) (c : cipher) ~(len_str : string) ~(ct : string)
    ~(tag : string) : string C.res =
  match
    p.aes_gcm_decrypt ~key:c.key ~nonce:(nonce_of c) ~aad:len_str
      ~ciphertext:ct ~tag
  with
  | None -> C.err (C.Net "aes-gcm tag verification failed")
  | Some body ->
      c.counter <- Int64.succ c.counter;
      C.decode_aead_body body

(* ---------- session / fd pump ---------- *)

type session = {
  prims : prims;
  fd : Unix.file_descr;
  role : role;
  mutable inbuf : string;
  mutable send_cipher : cipher_state;
  mutable recv_cipher : cipher_state;
  mutable send_seq : int; (* uint32, wraps; strict-kex resets at NEWKEYS *)
  mutable recv_seq : int;
  mutable strict_peer : bool;
    (* peer advertised strict-kex: no junk packets before NEWKEYS *)
  mutable strict : bool; (* both sides advertised: seq reset applies *)
  mutable pre_kex_junk : int;
    (* junk swallowed before peer KEXINIT was decoded; fatal if the
       peer then turns out to advertise strict-kex *)
  mutable established : bool; (* NEWKEYS done both ways *)
  mutable peer_version : string;
  mutable host_key_blob : string option; (* client side *)
  mutable session_id : string option;
  mutable negotiated : C.negotiated option;
  mutable next_channel_id : int;
  mutable userauth_started : bool; (* service request sent (client) *)
  mutable closed : bool;
  mutable junk_count : int; (* swallowed ignore/debug/ext-info budget *)
  base_timeout : float;
  mutable deadline : float option;
    (* absolute handshake deadline (Unix.gettimeofday clock);
       client clears at NEWKEYS, server at auth success
       (LoginGraceTime).  Env SA_SSH_HANDSHAKE_MS, default
       60000, 0 disables. *)
}

let handshake_deadline () : float option =
  let ms =
    match Sys.getenv_opt "SA_SSH_HANDSHAKE_MS" with
    | None -> 60000
    | Some v -> (try int_of_string v with _ -> 60000)
  in
  if ms <= 0 then None
  else Some (Unix.gettimeofday () +. (float_of_int ms /. 1000.0))

let clear_deadline (s : session) : unit =
  s.deadline <- None;
  (try
     Unix.setsockopt_float s.fd Unix.SO_RCVTIMEO s.base_timeout;
     Unix.setsockopt_float s.fd Unix.SO_SNDTIMEO s.base_timeout
   with Unix.Unix_error _ -> ())

(* Shrink socket timeouts to the remaining handshake budget so a
   slow-drip peer cannot hold the handshake past the deadline;
   each read/write re-arms. *)
let arm_deadline (s : session) : unit C.res =
  match s.deadline with
  | None -> C.ok ()
  | Some dl ->
      let remaining = dl -. Unix.gettimeofday () in
      if remaining <= 0.0 then
        C.err (C.Net "ssh handshake deadline exceeded")
      else begin
        let t = min s.base_timeout remaining in
        (try
           Unix.setsockopt_float s.fd Unix.SO_RCVTIMEO t;
           Unix.setsockopt_float s.fd Unix.SO_SNDTIMEO t
         with Unix.Unix_error _ -> ());
        C.ok ()
      end

let io_error (s : session) (what : string) (e : exn) : C.error =
  let msg = what ^ ": " ^ Printexc.to_string e in
  if s.established then C.Io msg else C.Net msg

let make_session (prims : prims) (role : role) (fd : Unix.file_descr)
    ?(timeout = 20.0) () : session =
  (* Writing to a peer that already closed must surface as EPIPE,
     not SIGPIPE killing the host process.  OCaml 4.14 Unix has no
     MSG_NOSIGNAL, so ignore the signal (process-global; standard
     for network code -- note tls_server.ml's Unix.write path has
     the same latent exposure and does not do this today). *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (try
     Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout;
     Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout
   with Unix.Unix_error _ -> ());
  (try Unix.setsockopt fd Unix.TCP_NODELAY true with Unix.Unix_error _ -> ());
  { prims; fd; role; inbuf = ""; send_cipher = Plain; recv_cipher = Plain;
    send_seq = 0; recv_seq = 0; strict_peer = false; strict = false;
    pre_kex_junk = 0; established = false; peer_version = "";
    host_key_blob = None; session_id = None; negotiated = None;
    next_channel_id = 0; userauth_started = false;
    closed = false; junk_count = 0; base_timeout = timeout;
    deadline = handshake_deadline () }

let write_all (s : session) (data : string) : unit C.res =
  let b = Bytes.of_string data in
  let len = Bytes.length b in
  let rec go off =
    if off >= len then C.ok ()
    else
      let* () = arm_deadline s in
      match Unix.write s.fd b off (len - off) with
      | 0 -> C.err (io_error s "write" End_of_file)
      | n -> go (off + n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> go off
      | exception e -> C.err (io_error s "write" e)
  in
  go 0

let read_more (s : session) : unit C.res =
  let buf = Bytes.create 16384 in
  let rec go () =
    let* () = arm_deadline s in
    match Unix.read s.fd buf 0 (Bytes.length buf) with
    | 0 -> C.err (io_error s "read" End_of_file)
    | n ->
        s.inbuf <- s.inbuf ^ Bytes.sub_string buf 0 n;
        C.ok ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
    | exception e -> C.err (io_error s "read" e)
  in
  go ()

let rec read_exactly (s : session) (n : int) : string C.res =
  if String.length s.inbuf >= n then begin
    let out = String.sub s.inbuf 0 n in
    s.inbuf <- String.sub s.inbuf n (String.length s.inbuf - n);
    C.ok out
  end
  else
    let* () = read_more s in
    read_exactly s n

(* One LF-terminated line, CR stripped.  Leftover bytes stay buffered
   for the packet layer (a peer may pipeline version + KEXINIT). *)
let rec read_line (s : session) : string C.res =
  match String.index_opt s.inbuf '\n' with
  | Some i ->
      let line = String.sub s.inbuf 0 i in
      s.inbuf <- String.sub s.inbuf (i + 1) (String.length s.inbuf - i - 1);
      let line =
        if String.length line > 0 && line.[String.length line - 1] = '\r'
        then String.sub line 0 (String.length line - 1)
        else line
      in
      C.ok line
  | None ->
      if String.length s.inbuf > 1024 then
        C.err (C.Net "version line too long")
      else
        let* () = read_more s in
        read_line s

(* ---------- packet layer ---------- *)

let send_packet (s : session) (payload : string) : unit C.res =
  let* wire =
    match s.send_cipher with
    | Plain ->
        let pad_len =
          C.padding_length ~block_size:8
            ~payload_len:(String.length payload)
        in
        C.encode_packet ~block_size:8
          ~padding:(s.prims.random_bytes pad_len) payload
    | Gcm c -> gcm_seal s.prims c payload
  in
  let* () = write_all s wire in
  s.send_seq <- (s.send_seq + 1) land 0xffffffff;
  C.ok ()

let recv_packet (s : session) : string C.res =
  let* len_str = read_exactly s 4 in
  let r = C.reader len_str in
  let* packet_length = C.get_u32 r in
  if packet_length < 5 || packet_length > C.max_packet_length then
    C.err (C.Net "bad packet_length")
  else if
    (match s.recv_cipher with
     | Plain -> (packet_length + 4) mod 8 <> 0
     | Gcm _ ->
         (* AEAD: packet_length itself is block aligned; accept the
            legacy total-aligned form too *)
         packet_length mod 8 <> 0 && (packet_length + 4) mod 8 <> 0)
  then C.err (C.Net "packet not block aligned")
  else
    let* payload =
      match s.recv_cipher with
      | Plain ->
          let* body = read_exactly s packet_length in
          let* payload, _ =
            C.decode_packet ~block_size:8 (len_str ^ body)
          in
          C.ok payload
      | Gcm c ->
          let* rest =
            read_exactly s (packet_length + C.aes256_gcm_tag_len)
          in
          let ct = String.sub rest 0 packet_length in
          let tag =
            String.sub rest packet_length C.aes256_gcm_tag_len
          in
          gcm_open s.prims c ~len_str ~ct ~tag
    in
    s.recv_seq <- (s.recv_seq + 1) land 0xffffffff;
    C.ok payload

let msg_code (payload : string) : int =
  if String.length payload = 0 then -1 else Char.code payload.[0]

(* Message numbers beyond Ssh_core's transport set (RFC 4252/4254). *)
let msg_ext_info = 7
let msg_userauth_request = 50
let msg_userauth_failure = 51
let msg_userauth_success = 52
let msg_userauth_banner = 53
let msg_userauth_info = 60 (* passwd-changereq / PK_OK / info-request *)
let msg_global_request = 80
let msg_request_success = 81
let msg_request_failure = 82
let msg_channel_open = 90
let msg_channel_open_confirmation = 91
let msg_channel_open_failure = 92
let msg_channel_window_adjust = 93
let msg_channel_data = 94
let msg_channel_extended_data = 95
let msg_channel_eof = 96
let msg_channel_close = 97
let msg_channel_request = 98
let msg_channel_success = 99
let msg_channel_failure = 100

let build (code : int) (f : Buffer.t -> unit) : string =
  let b = Buffer.create 128 in
  Buffer.add_char b (Char.chr code);
  f b;
  Buffer.contents b

(* Receive the next meaningful payload: swallow ignore/debug/
   unimplemented/ext-info (legal at any point), turn disconnect into
   an error.  Everything else is returned for the caller's state
   machine (global requests included -- channel loops answer them). *)
let rec recv_msg (s : session) : string C.res =
  let* payload = recv_packet s in
  match msg_code payload with
  | 2 | 3 | 4 | 7 ->
      if s.strict_peer && not s.established then
        C.err
          (C.Net
             (Printf.sprintf
                "strict-kex: unexpected message %d before NEWKEYS"
                (msg_code payload)))
      else begin
        if not s.established then
          s.pre_kex_junk <- s.pre_kex_junk + 1;
        s.junk_count <- s.junk_count + 1;
        if s.junk_count > 1000 then C.err (C.Net "junk packet flood")
        else recv_msg s (* ignore/unimplemented/debug/ext-info *)
      end
  | 1 ->
      let desc =
        let r = C.reader payload in
        match C.get_u8 r with
        | Error _ -> ""
        | Ok _ -> (
            match C.get_u32 r with
            | Error _ -> ""
            | Ok _ -> (
                match C.get_string r with Ok d -> d | Error _ -> ""))
      in
      C.err (C.Net ("peer disconnect" ^ if desc = "" then "" else ": " ^ desc))
  | _ -> C.ok payload

(* Answer a global request with failure when want-reply (e.g.
   keepalive@openssh.com); returns true if [payload] was one. *)
let handle_global (s : session) (payload : string) : bool C.res =
  if msg_code payload <> msg_global_request then C.ok false
  else begin
    let r = C.reader payload in
    let* _ = C.get_u8 r in
    let* _name = C.get_string r in
    let* want_reply = C.get_boolean r in
    if want_reply then
      let* () = send_packet s (build msg_request_failure (fun _ -> ())) in
      C.ok true
    else C.ok true
  end

(* ---------- identification string (RFC 4253 sec.4.2) ---------- *)

let exchange_versions (s : session) : unit C.res =
  let* () = write_all s (C.our_version ^ "\r\n") in
  let rec go banner_left =
    let* line = read_line s in
    if String.length line >= 4 && String.sub line 0 4 = "SSH-" then
      let* v = C.parse_version_line line in
      s.peer_version <- v;
      C.ok ()
    else if banner_left <= 0 then
      C.err (C.Net "too many banner lines before SSH version")
    else if String.length line > 255 then
      C.err (C.Net "banner line too long")
    else go (banner_left - 1)
  in
  go 50

(* ---------- kex: KEXINIT + curve25519-sha256 + NEWKEYS ---------- *)

let our_kexinit (p : prims) (role : role) ?kexinit_override () : C.kexinit =
  let k = C.default_kexinit ~cookie:(p.random_bytes 16) in
  let strict_name =
    match role with
    | Client -> C.strict_kex_client
    | Server -> C.strict_kex_server
  in
  let k =
    { k with C.kex_algorithms = k.C.kex_algorithms @ [ strict_name ] }
  in
  let k =
    match kexinit_override with None -> k | Some f -> f k
  in
  (* Only ssh-ed25519 host-key verification/signing exists in this
     draft; do not advertise ecdsa/rsa from the core default list or
     negotiation could pick an algorithm we then cannot check.
     Cipher list aes256-gcm then aes128-gcm (CTR/HMAC: NOTES.md).
     Strict-kex advertised (Terrapin); ext-info not advertised. *)
  { k with C.host_key_algorithms = [ "ssh-ed25519" ] }

let x25519_basepoint = "\009" ^ String.make 31 '\000'

let ed25519_blob (pub : string) : string =
  let b = Buffer.create 64 in
  C.put_string b "ssh-ed25519";
  C.put_string b pub;
  Buffer.contents b

let parse_ed25519_blob (blob : string) : string C.res =
  let r = C.reader blob in
  let* alg = C.get_string r in
  if alg <> "ssh-ed25519" then C.err (C.Net ("host key alg " ^ alg))
  else
    let* pub = C.get_string r in
    let* () = C.expect_end r in
    if String.length pub <> 32 then C.err (C.Net "bad ed25519 pub length")
    else C.ok pub

let signature_blob (sig_bytes : string) : string =
  let b = Buffer.create 96 in
  C.put_string b "ssh-ed25519";
  C.put_string b sig_bytes;
  Buffer.contents b

(* Full transport handshake.  Client: [host_seed] must be None.
   Server: [host_seed] is the 32-byte Ed25519 seed of the host key. *)
let do_kex (s : session) ~(host_seed : string option) ?kexinit_override ()
    : unit C.res =
  let* () = exchange_versions s in
  let v_c, v_s =
    match s.role with
    | Client -> (C.our_version, s.peer_version)
    | Server -> (s.peer_version, C.our_version)
  in
  let ours = our_kexinit s.prims s.role ?kexinit_override () in
  let* our_payload = C.encode_kexinit ours in
  let* () = send_packet s our_payload in
  let* peer_payload = recv_msg s in
  let* peer = C.decode_kexinit peer_payload in
  let peer_strict_name =
    match s.role with
    | Client -> C.strict_kex_server
    | Server -> C.strict_kex_client
  in
  let our_strict_name =
    match s.role with
    | Client -> C.strict_kex_client
    | Server -> C.strict_kex_server
  in
  s.strict_peer <- List.mem peer_strict_name peer.C.kex_algorithms;
  s.strict <-
    s.strict_peer && List.mem our_strict_name ours.C.kex_algorithms;
  let* () =
    if s.strict_peer && s.pre_kex_junk > 0 then
      C.err (C.Net "strict-kex: junk packet before KEXINIT")
    else C.ok ()
  in
  let i_c, i_s =
    match s.role with
    | Client -> (our_payload, peer_payload)
    | Server -> (peer_payload, our_payload)
  in
  let client_kex, server_kex =
    match s.role with Client -> (ours, peer) | Server -> (peer, ours)
  in
  let* neg = C.negotiate_all ~client:client_kex ~server:server_kex in
  if not (C.is_curve25519_kex neg.C.kex) then
    C.err (C.Unsupported ("kex " ^ neg.C.kex))
  else if neg.C.host_key <> "ssh-ed25519" then
    C.err (C.Unsupported ("host key " ^ neg.C.host_key))
  else if C.gcm_key_len_of neg.C.enc_c2s = None
          || C.gcm_key_len_of neg.C.enc_s2c = None
  then C.err (C.Unsupported "cipher (only aes256/128-gcm@openssh.com)")
  else if neg.C.comp_c2s <> "none" || neg.C.comp_s2c <> "none" then
    C.err (C.Unsupported "compression")
  else begin
    s.negotiated <- Some neg;
    (* Guessed first kex packet (RFC 4253 sec.7.1): if the peer sent
       one and its guess (first kex/host-key algorithms) is not what
       was negotiated, that packet must be discarded.  We never guess. *)
    let* () =
      let first = function [] -> "" | x :: _ -> x in
      if peer.C.first_kex_packet_follows
         && (first peer.C.kex_algorithms <> neg.C.kex
             || first peer.C.host_key_algorithms <> neg.C.host_key)
      then
        let* discarded = recv_packet s in
        let want =
          match s.role with
          | Client -> C.msg_kex_ecdh_reply
          | Server -> C.msg_kex_ecdh_init
        in
        if msg_code discarded <> want then
          C.err (C.Net "guessed kex packet has unexpected type")
        else C.ok ()
      else C.ok ()
    in
    let priv = s.prims.random_bytes 32 in
    let q_ours = s.prims.x25519 ~scalar:priv ~u:x25519_basepoint in
    if String.length q_ours <> 32 || C.is_all_zero q_ours then
      C.err (C.Net "x25519 public key generation failed")
    else
      (* Exchange Q_C/Q_S and, server-side, K_S + signature over H.
         Both sides send before blocking on the peer where the
         protocol allows, so a socketpair/TCP peer cannot deadlock. *)
      let* q_c, q_s, k_s =
        match s.role with
        | Client ->
            let* init = C.encode_kex_ecdh_init q_ours in
            let* () = send_packet s init in
            let* reply_payload = recv_msg s in
            let* reply = C.decode_kex_ecdh_reply reply_payload in
            C.ok (q_ours, reply.C.q_s, reply)
        | Server -> (
            match host_seed with
            | None -> C.err (C.Invalid "server kex needs host_seed")
            | Some seed ->
                let* init_payload = recv_msg s in
                let* q_c = C.decode_kex_ecdh_init init_payload in
                let pub = s.prims.ed25519_public_key seed in
                let blob = ed25519_blob pub in
                (* K and H are computed below for both roles; the
                   server needs H now to sign it, so compute here and
                   let the shared path recompute identically. *)
                let k = s.prims.x25519 ~scalar:priv ~u:q_c in
                if C.is_all_zero k then
                  C.err (C.Net "x25519 shared secret is zero")
                else
                  let h =
                    s.prims.sha256
                      (C.exchange_hash_input ~v_c ~v_s ~i_c ~i_s
                         ~k_s:blob ~q_c ~q_s:q_ours ~k)
                  in
                  let sig_blob =
                    signature_blob (s.prims.ed25519_sign ~seed h)
                  in
                  let* () =
                    send_packet s
                      (C.encode_kex_ecdh_reply
                         { C.host_key_blob = blob; q_s = q_ours;
                           signature = sig_blob })
                  in
                  C.ok
                    ( q_c, q_ours,
                      { C.host_key_blob = blob; q_s = q_ours;
                        signature = sig_blob } ))
      in
      let q_peer = match s.role with Client -> q_s | Server -> q_c in
      let k = s.prims.x25519 ~scalar:priv ~u:q_peer in
      if String.length k <> 32 || C.is_all_zero k then
        C.err (C.Net "x25519 shared secret is zero/short")
      else
        let h =
          s.prims.sha256
            (C.exchange_hash_input ~v_c ~v_s ~i_c ~i_s
               ~k_s:k_s.C.host_key_blob ~q_c ~q_s ~k)
        in
        let* () =
          match s.role with
          | Server -> C.ok ()
          | Client ->
              (* Host-key checkpoints 1+2 (Ssh_core notes): blob alg
                 equals negotiated, signature over H verifies under
                 the blob key.  Checkpoint 3 (identity/fingerprint)
                 is the caller's, before auth -- sci split. *)
              let* blob_alg = C.host_key_algorithm k_s.C.host_key_blob in
              if blob_alg <> neg.C.host_key then
                C.err (C.Net "host key blob alg != negotiated")
              else
                let* pub = parse_ed25519_blob k_s.C.host_key_blob in
                let* sig_alg, sig_bytes =
                  C.parse_signature_blob k_s.C.signature
                in
                if sig_alg <> "ssh-ed25519"
                   || String.length sig_bytes <> 64
                then C.err (C.Net "bad host key signature blob")
                else if not (s.prims.ed25519_verify ~pub h sig_bytes) then
                  C.err (C.Net "host key signature over H invalid")
                else begin
                  s.host_key_blob <- Some k_s.C.host_key_blob;
                  C.ok ()
                end
        in
        let key_len_of enc =
          match C.gcm_key_len_of enc with Some n -> n | None -> 32
        in
        let keys =
          C.derive_transport_keys ~hash:s.prims.sha256 ~k ~h
            ~session_id:h ~key_len_c2s:(key_len_of neg.C.enc_c2s)
            ~key_len_s2c:(key_len_of neg.C.enc_s2c)
            ~iv_len:C.aes256_gcm_iv_len ~mac_len:0
        in
        let send_key, send_iv, recv_key, recv_iv =
          match s.role with
          | Client ->
              (keys.C.key_c2s, keys.C.iv_c2s, keys.C.key_s2c, keys.C.iv_s2c)
          | Server ->
              (keys.C.key_s2c, keys.C.iv_s2c, keys.C.key_c2s, keys.C.iv_c2s)
        in
        (* NEWKEYS: send ours (still plain), switch send direction,
           then the peer's NEWKEYS switches the receive direction. *)
        let* () = send_packet s (build C.msg_newkeys (fun _ -> ())) in
        if s.strict then s.send_seq <- 0;
        s.send_cipher <- Gcm { key = send_key; iv = send_iv; counter = 0L };
        let* nk = recv_msg s in
        if msg_code nk <> C.msg_newkeys || String.length nk <> 1 then
          C.err (C.Net "expected NEWKEYS")
        else begin
          if s.strict then s.recv_seq <- 0;
          s.recv_cipher <-
            Gcm { key = recv_key; iv = recv_iv; counter = 0L };
          s.session_id <- Some h;
          s.established <- true;
          if s.role = Client then clear_deadline s;
          C.ok ()
        end
  end

let handshake_client (prims : prims) (fd : Unix.file_descr) ?timeout
    ?kexinit_override () : session C.res =
  let s = make_session prims Client fd ?timeout () in
  match do_kex s ~host_seed:None ?kexinit_override () with
  | Ok () -> C.ok s
  | Error _ as e ->
      (try Unix.close fd with Unix.Unix_error _ -> ());
      e

let handshake_server (prims : prims) (fd : Unix.file_descr)
    ~(host_seed : string) ?timeout ?kexinit_override () : session C.res =
  if String.length host_seed <> 32 then
    C.err (C.Invalid "host_seed must be 32 bytes")
  else
    let s = make_session prims Server fd ?timeout () in
    match do_kex s ~host_seed:(Some host_seed) ?kexinit_override () with
    | Ok () -> C.ok s
    | Error _ as e ->
        (try Unix.close fd with Unix.Unix_error _ -> ());
        e

let fingerprint (s : session) : string C.res =
  match s.host_key_blob with
  | None -> C.err (C.Invalid "no host key blob (server side?)")
  | Some blob -> C.ok (C.fingerprint ~hash:s.prims.sha256 blob)

let disconnect (s : session) : unit =
  if not s.closed then begin
    s.closed <- true;
    (try
       ignore
         (send_packet s
            (build C.msg_disconnect (fun b ->
                 C.put_u32 b 11; (* SSH_DISCONNECT_BY_APPLICATION *)
                 C.put_string b "bye";
                 C.put_string b "")))
     with _ -> ());
    try Unix.close s.fd with Unix.Unix_error _ -> ()
  end

(* ---------- password userauth (RFC 4252) ---------- *)

let auth_failure_payload (methods : string list) : string =
  build msg_userauth_failure (fun b ->
      C.put_name_list b methods;
      C.put_boolean b false (* partial success *))

let ensure_userauth_service (s : session) : unit C.res =
  if s.userauth_started then C.ok ()
  else begin
    s.userauth_started <- true;
    let* () =
      send_packet s
        (build C.msg_service_request (fun b ->
             C.put_string b "ssh-userauth"))
    in
    let rec wait_accept () =
      let* payload = recv_msg s in
      match msg_code payload with
      | 6 -> C.ok ()
      | 53 -> wait_accept () (* banner *)
      | _ -> C.err (C.Net "expected service accept")
    in
    wait_accept ()
  end

let client_auth_password (s : session) ~(user : string)
    ~(password : string) : unit C.res =
  (* Service request only on the first auth attempt; retries after a
     failure go straight to a new userauth request (RFC 4252). *)
  let* () = ensure_userauth_service s in
  let* () =
    send_packet s
      (build msg_userauth_request (fun b ->
           C.put_string b user;
           C.put_string b "ssh-connection";
           C.put_string b "password";
           C.put_boolean b false; (* not a password change *)
           C.put_string b password))
  in
  let rec wait_result () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 52 -> C.ok ()
    | 53 -> wait_result () (* banner, may repeat *)
    | 51 ->
        let r = C.reader payload in
        let _methods =
          match C.get_u8 r with
          | Error _ -> []
          | Ok _ -> (
              match C.get_name_list r with Ok m -> m | Error _ -> [])
        in
        (* Ssh_core.Access_denied carries no payload; sci maps to 4 *)
        C.err C.Access_denied
    | 60 -> C.err C.Access_denied (* password change: unsupported *)
    | n -> C.err (C.Net (Printf.sprintf "unexpected auth msg %d" n))
  in
  wait_result ()

(* Server side: service accept + password attempts via callback.
   "none" and other methods get a failure listing password (sci/
   libssh auth_next swallows none the same way).  Returns the
   authenticated user.  NOTE: sci's server_auth_next pending-message
   state machine is NOT this callback shape; the interp layer must
   adapt (see NOTES.md) -- this draft proves the wire path. *)
let server_auth_password (s : session)
    ~(handler : user:string -> password:string -> bool) : string C.res =
  let* payload = recv_msg s in
  if msg_code payload <> C.msg_service_request then
    C.err (C.Net "expected service request")
  else
    let r = C.reader payload in
    let* _ = C.get_u8 r in
    let* service = C.get_string r in
    if service <> "ssh-userauth" then
      C.err (C.Net ("unknown service " ^ service))
    else
      let* () =
        send_packet s
          (build C.msg_service_accept (fun b ->
               C.put_string b "ssh-userauth"))
      in
      let rec loop attempts_left =
        if attempts_left <= 0 then
          C.err C.Access_denied (* too many auth attempts *)
        else
          let* payload = recv_msg s in
          if msg_code payload <> msg_userauth_request then
            let* was_global = handle_global s payload in
            if was_global then loop attempts_left
            else C.err (C.Net "expected userauth request")
          else
            let r = C.reader payload in
            let* _ = C.get_u8 r in
            let* user = C.get_string r in
            let* _service = C.get_string r in
            let* method_ = C.get_string r in
            if method_ = "password" then
              let* change = C.get_boolean r in
              if change then
                let* () =
                  send_packet s (auth_failure_payload [ "password" ])
                in
                loop (attempts_left - 1)
              else
                let* password = C.get_string r in
                if handler ~user ~password then
                  let* () =
                    send_packet s
                      (build msg_userauth_success (fun _ -> ()))
                  in
                  clear_deadline s;
                  C.ok user
                else
                  let* () =
                    send_packet s (auth_failure_payload [ "password" ])
                  in
                  loop (attempts_left - 1)
            else
              (* none / publickey / keyboard-interactive: not offered *)
              let* () =
                send_packet s (auth_failure_payload [ "password" ])
              in
              loop (attempts_left - 1)
      in
      loop 20

(* ---------- channel exec (RFC 4254) ---------- *)

let our_window = 2 * 1024 * 1024 (* sci client: 2MiB *)
let our_max_packet = 32768 (* sci client *)
let exec_capture_cap = 64 * 1024 * 1024 (* sci exec cap *)

type exec_result = { stdout : string; stderr : string; exit_status : int }

let channel_failure (s : session) (peer_id : int) : unit C.res =
  send_packet s
    (build msg_channel_failure (fun b -> C.put_u32 b peer_id))

let send_window_adjust (s : session) (peer_id : int) (add : int) :
    unit C.res =
  send_packet s
    (build msg_channel_window_adjust (fun b ->
         C.put_u32 b peer_id;
         C.put_u32 b add))

(* Inbound window enforcement: peer may not send more than the
   window we advertised (our_window) plus adjusts we issued.
   Deduct before buffering; refill when an adjust is sent. *)
let window_deduct (remaining : int ref) (len : int) : unit C.res =
  if len > !remaining then
    C.err (C.Net "channel window exceeded")
  else begin
    remaining := !remaining - len;
    C.ok ()
  end

(* Outbound peer window is a uint32; cap accumulation. *)
let window_credit (window : int ref) (add : int) : unit =
  window := min 0xffffffff (!window + add)

(* Client: open session channel, exec, capture until close.
   stdout/stderr are consumed interleaved as they arrive (sci reads
   stdout to EOF first and can deadlock on a stderr flood; result set
   is the same, this order cannot stall).  Window is topped up as
   data is consumed so >2MiB output flows. *)
let client_exec (s : session) ~(command : string) : exec_result C.res =
  let local_id = s.next_channel_id in
  s.next_channel_id <- local_id + 1;
  let* () =
    send_packet s
      (build msg_channel_open (fun b ->
           C.put_string b "session";
           C.put_u32 b local_id;
           C.put_u32 b our_window;
           C.put_u32 b our_max_packet))
  in
  let rec wait_open () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 91 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* recipient = C.get_u32 r in
        let* sender = C.get_u32 r in
        let* _window = C.get_u32 r in
        let* _max_packet = C.get_u32 r in
        if recipient <> local_id then C.err (C.Net "channel id mismatch")
        else C.ok sender
    | 92 -> C.err (C.Io "channel open refused")
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_open ()
        else C.err (C.Net "unexpected msg during channel open")
  in
  let* peer_id = wait_open () in
  let* () =
    send_packet s
      (build msg_channel_request (fun b ->
           C.put_u32 b peer_id;
           C.put_string b "exec";
           C.put_boolean b true; (* want-reply, as sci *)
           C.put_string b command))
  in
  let stdout = Buffer.create 8192 in
  let stderr = Buffer.create 8192 in
  let exit_status = ref (-1) in
  let exec_accepted = ref false in
  let unadjusted = ref 0 in
  let in_remaining = ref our_window in
  let maybe_adjust () =
    if !unadjusted >= 512 * 1024 then begin
      let add = !unadjusted in
      unadjusted := 0;
      in_remaining := !in_remaining + add;
      send_window_adjust s peer_id add
    end
    else C.ok ()
  in
  let append_capped buf data =
    let* () = window_deduct in_remaining (String.length data) in
    if Buffer.length stdout + Buffer.length stderr + String.length data
       > exec_capture_cap
    then C.err (C.Io "exec output exceeds 64MiB cap")
    else begin
      Buffer.add_string buf data;
      unadjusted := !unadjusted + String.length data;
      maybe_adjust ()
    end
  in
  let rec loop () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 99 ->
        exec_accepted := true;
        loop ()
    | 100 ->
        if !exec_accepted then loop ()
        else C.err (C.Io "exec request refused")
    | 94 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* data = C.get_string r in
        let* () = append_capped stdout data in
        loop ()
    | 95 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* data_type = C.get_u32 r in
        let* data = C.get_string r in
        let* () =
          if data_type = 1 then append_capped stderr data
          else window_deduct in_remaining (String.length data)
        in
        loop ()
    | 93 -> loop () (* window adjust for our sends; exec sends none *)
    | 96 -> loop () (* eof; close follows *)
    | 97 ->
        (* reply close, then deliver everything already queued *)
        let* () =
          send_packet s
            (build msg_channel_close (fun b -> C.put_u32 b peer_id))
        in
        if not !exec_accepted then C.err (C.Io "channel closed pre-exec")
        else
          C.ok
            { stdout = Buffer.contents stdout;
              stderr = Buffer.contents stderr;
              exit_status = !exit_status }
    | 98 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* req = C.get_string r in
        let* want_reply = C.get_boolean r in
        let* () =
          if req = "exit-status" then begin
            let* code = C.get_u32 r in
            exit_status := code;
            C.ok ()
          end
          else if req = "exit-signal" then begin
            (* sci surfaces no signal name; exit stays -1 *)
            C.ok ()
          end
          else if want_reply then channel_failure s peer_id
          else C.ok ()
        in
        loop ()
    | 90 ->
        (* peer-initiated channel (agent/x11/tcpip): refuse *)
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _type = C.get_string r in
        let* sender = C.get_u32 r in
        let* () =
          send_packet s
            (build msg_channel_open_failure (fun b ->
                 C.put_u32 b sender;
                 C.put_u32 b 2; (* connect failed / administratively *)
                 C.put_string b "unsupported channel type";
                 C.put_string b ""))
        in
        loop ()
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then loop ()
        else C.err (C.Net "unexpected msg during exec")
  in
  loop ()

(* Server: accept one session channel + exec request, run handler,
   stream stdout/stderr respecting peer window/max-packet, then
   exit-status, eof, close (separate packets; see NOTES.md pacing
   note re libssh2).  pty/env requests are accepted and ignored
   (sci server pump behaviour; env therefore has no effect), shell
   is refused in this draft.  Returns the command that ran. *)
let server_exec_once (s : session)
    ~(handler : command:string -> string * string * int) : string C.res =
  let local_id = s.next_channel_id in
  s.next_channel_id <- local_id + 1;
  let rec wait_open () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 90 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* chan_type = C.get_string r in
        let* sender = C.get_u32 r in
        let* window = C.get_u32 r in
        let* max_packet = C.get_u32 r in
        if chan_type <> "session" then
          let* () =
            send_packet s
              (build msg_channel_open_failure (fun b ->
                   C.put_u32 b sender;
                   C.put_u32 b 3; (* unknown channel type *)
                   C.put_string b "only session channels";
                   C.put_string b ""))
          in
          wait_open ()
        else
          let* () =
            send_packet s
              (build msg_channel_open_confirmation (fun b ->
                   C.put_u32 b sender;
                   C.put_u32 b local_id;
                   C.put_u32 b our_window;
                   C.put_u32 b our_max_packet))
          in
          C.ok (sender, ref window, max_packet)
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_open ()
        else C.err (C.Net "expected channel open")
  in
  let* peer_id, peer_window, peer_max = wait_open () in
  let stdin_unadjusted = ref 0 in
  let in_remaining = ref our_window in
  (* Pump one inbound message while blocked on peer window / waiting
     for close.  Returns `Closed on channel close. *)
  let pump_inbound () : [ `Ok | `Closed ] C.res =
    let* payload = recv_msg s in
    match msg_code payload with
    | 93 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* add = C.get_u32 r in
        window_credit peer_window add;
        C.ok `Ok
    | 94 | 95 ->
        (* stdin: discard, top the peer's window back up *)
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* () =
          if msg_code payload = 95 then
            let* _type = C.get_u32 r in
            C.ok ()
          else C.ok ()
        in
        let* data = C.get_string r in
        let* () = window_deduct in_remaining (String.length data) in
        stdin_unadjusted := !stdin_unadjusted + String.length data;
        if !stdin_unadjusted >= 512 * 1024 then begin
          let add = !stdin_unadjusted in
          stdin_unadjusted := 0;
          in_remaining := !in_remaining + add;
          let* () = send_window_adjust s peer_id add in
          C.ok `Ok
        end
        else C.ok `Ok
    | 96 -> C.ok `Ok (* eof *)
    | 97 -> C.ok `Closed
    | 98 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* _req = C.get_string r in
        let* want_reply = C.get_boolean r in
        if want_reply then
          let* () = channel_failure s peer_id in
          C.ok `Ok
        else C.ok `Ok
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then C.ok `Ok
        else C.err (C.Net "unexpected msg on channel")
  in
  let send_data ~(extended : bool) (data : string) : unit C.res =
    let overhead = if extended then 13 else 9 in
    let chunk_cap = min peer_max our_max_packet - overhead in
    if chunk_cap <= 0 then C.err (C.Net "peer max packet too small")
    else
      let rec go off =
        if off >= String.length data then C.ok ()
        else if !peer_window <= 0 then
          let* st = pump_inbound () in
          match st with
          | `Closed -> C.err (C.Io "channel closed by peer mid-output")
          | `Ok -> go off
        else
          let n =
            min (String.length data - off) (min chunk_cap !peer_window)
          in
          let chunk = String.sub data off n in
          let* () =
            send_packet s
              (build
                 (if extended then msg_channel_extended_data
                  else msg_channel_data)
                 (fun b ->
                   C.put_u32 b peer_id;
                   if extended then C.put_u32 b 1;
                   C.put_string b chunk))
          in
          peer_window := !peer_window - n;
          go (off + n)
      in
      go 0
  in
  let rec wait_exec () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 98 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* req = C.get_string r in
        let* want_reply = C.get_boolean r in
        if req = "exec" then
          let* command = C.get_string r in
          let* () =
            if want_reply then
              send_packet s
                (build msg_channel_success (fun b -> C.put_u32 b peer_id))
            else C.ok ()
          in
          C.ok command
        else if req = "pty-req" || req = "env" then
          (* accepted-and-ignored, matching the sci server pump *)
          let* () =
            if want_reply then
              send_packet s
                (build msg_channel_success (fun b -> C.put_u32 b peer_id))
            else C.ok ()
          in
          wait_exec ()
        else
          let* () =
            if want_reply then channel_failure s peer_id else C.ok ()
          in
          wait_exec ()
    | 94 | 95 | 93 | 96 ->
        (* stdin/window/eof before exec: reuse the pump logic by
           re-dispatching is complex; these are rare pre-exec, treat
           window adjust minimally and ignore the rest. *)
        if msg_code payload = 93 then begin
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* _recipient = C.get_u32 r in
          let* add = C.get_u32 r in
          window_credit peer_window add;
          wait_exec ()
        end
        else wait_exec ()
    | 97 -> C.err (C.Io "channel closed before exec")
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_exec ()
        else C.err (C.Net "expected channel request")
  in
  let* command = wait_exec () in
  let out, err_out, code =
    try handler ~command
    with e -> ("", "handler exception: " ^ Printexc.to_string e ^ "\n", 1)
  in
  let* () = send_data ~extended:false out in
  let* () = send_data ~extended:true err_out in
  let* () =
    send_packet s
      (build msg_channel_request (fun b ->
           C.put_u32 b peer_id;
           C.put_string b "exit-status";
           C.put_boolean b false;
           C.put_u32 b code))
  in
  let* () =
    send_packet s (build msg_channel_eof (fun b -> C.put_u32 b peer_id))
  in
  let* () =
    send_packet s (build msg_channel_close (fun b -> C.put_u32 b peer_id))
  in
  (* Wait for the peer's close; a bare TCP EOF here is also fine. *)
  let rec wait_close () =
    match pump_inbound () with
    | Ok `Closed -> C.ok command
    | Ok `Ok -> wait_close ()
    | Error _ -> C.ok command
  in
  wait_close ()

(* ---------- TCP helpers ---------- *)

(* getaddrinfo-based connect (IPv4+IPv6; sci client is IPv4-only, a
   superset -- failures still map to Net/7).  20s timeouts are set
   on the session, not the connect itself. *)
let connect_tcp ~(host : string) ~(port : int) : Unix.file_descr C.res =
  if port < 1 || port > 65535 then C.err (C.Invalid "port out of range")
  else
    let addrs =
      try
        Unix.getaddrinfo host (string_of_int port)
          [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
      with _ -> []
    in
    let rec try_all = function
      | [] -> C.err (C.Net ("cannot connect to " ^ host))
      | ai :: rest -> (
          let fd = Unix.socket ai.Unix.ai_family ai.Unix.ai_socktype 0 in
          match Unix.connect fd ai.Unix.ai_addr with
          | () -> C.ok fd
          | exception _ ->
              (try Unix.close fd with Unix.Unix_error _ -> ());
              try_all rest)
    in
    try_all addrs

let client_connect (prims : prims) ~(host : string) ~(port : int)
    ?timeout () : session C.res =
  let* fd = connect_tcp ~host ~port in
  handshake_client prims fd ?timeout ()

let listen_tcp ~(addr : string) ~(port : int) ~(backlog : int) :
    Unix.file_descr C.res =
  try
    let ip =
      if addr = "" then Unix.inet_addr_any
      else Unix.inet_addr_of_string addr
    in
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (ip, port));
    Unix.listen fd backlog;
    C.ok fd
  with e -> C.err (C.Io ("listen: " ^ Printexc.to_string e))

let accept_one (listen_fd : Unix.file_descr) : Unix.file_descr C.res =
  let rec go () =
    match Unix.accept listen_fd with
    | fd, _ -> C.ok fd
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
    | exception e -> C.err (C.Net ("accept: " ^ Printexc.to_string e))
  in
  go ()

let real_prims : prims =
  { sha256 = Tls_server.sha256;
    x25519 = Tls_server.x25519;
    aes_gcm_encrypt = Tls_server.aes_gcm_encrypt;
    aes_gcm_decrypt = Tls_server.aes_gcm_decrypt;
    random_bytes = Tls_server.random_bytes;
    ed25519_public_key = Tls_server.ed_public_key;
    ed25519_sign = (fun ~seed msg -> Tls_server.ed_sign seed msg);
    ed25519_verify =
      (fun ~pub msg sig_bytes -> Tls_server.ed_verify pub msg sig_bytes) }

(* ---------- publickey userauth + key-file parsing ---------- *)

let publickey_auth_data (s : session) ~(user : string) ~(blob : string)
    : string C.res =
  match s.session_id with
  | None -> C.err (C.Net "publickey auth before kex")
  | Some sid ->
      let b = Buffer.create 256 in
      C.put_string b sid;
      Buffer.add_char b (Char.chr msg_userauth_request);
      C.put_string b user;
      C.put_string b "ssh-connection";
      C.put_string b "publickey";
      C.put_boolean b true;
      C.put_string b "ssh-ed25519";
      C.put_string b blob;
      C.ok (Buffer.contents b)

let client_auth_publickey_ed25519 (s : session) ~(user : string)
    ~(seed : string) : unit C.res =
  if String.length seed <> 32 then
    C.err (C.Invalid "ed25519 seed must be 32 bytes")
  else
    let pub = s.prims.ed25519_public_key seed in
    let blob = ed25519_blob pub in
    let* () = ensure_userauth_service s in
    let* () =
      send_packet s
        (build msg_userauth_request (fun b ->
             C.put_string b user;
             C.put_string b "ssh-connection";
             C.put_string b "publickey";
             C.put_boolean b false;
             C.put_string b "ssh-ed25519";
             C.put_string b blob))
    in
    let accepted_without_sig = ref false in
    let rec wait_query () =
      let* payload = recv_msg s in
      match msg_code payload with
      | 60 -> C.ok ()
      | 52 ->
          accepted_without_sig := true;
          C.ok ()
      | 53 -> wait_query ()
      | 51 -> C.err C.Access_denied
      | n -> C.err (C.Net (Printf.sprintf "unexpected auth msg %d" n))
    in
    let* () = wait_query () in
    if !accepted_without_sig then C.ok ()
    else
      let* data = publickey_auth_data s ~user ~blob in
      let sig_blob =
        signature_blob (s.prims.ed25519_sign ~seed data)
      in
      let* () =
        send_packet s
          (build msg_userauth_request (fun b ->
               C.put_string b user;
               C.put_string b "ssh-connection";
               C.put_string b "publickey";
               C.put_boolean b true;
               C.put_string b "ssh-ed25519";
               C.put_string b blob;
               C.put_string b sig_blob))
      in
      let rec wait_result () =
        let* payload = recv_msg s in
        match msg_code payload with
        | 52 -> C.ok ()
        | 53 -> wait_result ()
        | 51 | 60 -> C.err C.Access_denied
        | n -> C.err (C.Net (Printf.sprintf "unexpected auth msg %d" n))
      in
      wait_result ()

(* Server auth with password and/or ed25519 publickey callbacks.
   Publickey handler is called for the unsigned query (signed=false)
   and again for the signed request after signature verification
   (signed=true); it decides by user + key blob. *)
let server_auth (s : session)
    ~(password_handler : (user:string -> password:string -> bool) option)
    ~(publickey_handler :
       (user:string -> blob:string -> signed:bool -> bool) option)
    : string C.res =
  let* payload = recv_msg s in
  if msg_code payload <> C.msg_service_request then
    C.err (C.Net "expected service request")
  else
    let r = C.reader payload in
    let* _ = C.get_u8 r in
    let* service = C.get_string r in
    if service <> "ssh-userauth" then
      C.err (C.Net ("unknown service " ^ service))
    else
      let methods =
        (if password_handler <> None then [ "password" ] else [])
        @ if publickey_handler <> None then [ "publickey" ] else []
      in
      let* () =
        send_packet s
          (build C.msg_service_accept (fun b ->
               C.put_string b "ssh-userauth"))
      in
      let fail attempts =
        let* () = send_packet s (auth_failure_payload methods) in
        C.ok (attempts - 1)
      in
      let rec loop attempts_left =
        if attempts_left <= 0 then C.err C.Access_denied
        else
          let* payload = recv_msg s in
          if msg_code payload <> msg_userauth_request then
            let* was_global = handle_global s payload in
            if was_global then loop attempts_left
            else C.err (C.Net "expected userauth request")
          else
            let r = C.reader payload in
            let* _ = C.get_u8 r in
            let* user = C.get_string r in
            let* _service = C.get_string r in
            let* method_ = C.get_string r in
            if method_ = "password" then
              match password_handler with
              | None ->
                  let* left = fail attempts_left in
                  loop left
              | Some handler ->
                  let* change = C.get_boolean r in
                  if change then
                    let* left = fail attempts_left in
                    loop left
                  else
                    let* password = C.get_string r in
                    if handler ~user ~password then
                      let* () =
                        send_packet s
                          (build msg_userauth_success (fun _ -> ()))
                      in
                      clear_deadline s;
                      C.ok user
                    else
                      let* left = fail attempts_left in
                      loop left
            else if method_ = "publickey" then
              match publickey_handler with
              | None ->
                  let* left = fail attempts_left in
                  loop left
              | Some handler -> (
                  let* has_sig = C.get_boolean r in
                  let* alg = C.get_string r in
                  let* blob = C.get_string r in
                  if alg <> "ssh-ed25519" then
                    let* left = fail attempts_left in
                    loop left
                  else if not has_sig then
                    if handler ~user ~blob ~signed:false then
                      let* () =
                        send_packet s
                          (build msg_userauth_info (fun b ->
                               C.put_string b alg;
                               C.put_string b blob))
                      in
                      loop attempts_left
                    else
                      let* left = fail attempts_left in
                      loop left
                  else
                    let* sig_blob = C.get_string r in
                    let verified =
                      match
                        ( parse_ed25519_blob blob,
                          C.parse_signature_blob sig_blob,
                          publickey_auth_data s ~user ~blob )
                      with
                      | Ok pub, Ok (sig_alg, sig_bytes), Ok data ->
                          sig_alg = "ssh-ed25519"
                          && String.length sig_bytes = 64
                          && s.prims.ed25519_verify ~pub data sig_bytes
                      | _ -> false
                    in
                    if verified && handler ~user ~blob ~signed:true then
                      let* () =
                        send_packet s
                          (build msg_userauth_success (fun _ -> ()))
                      in
                      clear_deadline s;
                      C.ok user
                    else
                      let* left = fail attempts_left in
                      loop left)
            else
              let* left = fail attempts_left in
              loop left
      in
      loop 20

let base64_decode (s : string) : string option =
  let val_of = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  let clean =
    String.concat ""
      (List.filter_map
         (fun line ->
           let line = String.trim line in
           if line = "" then None else Some line)
         (String.split_on_char '\n' s))
  in
  let n = String.length clean in
  if n mod 4 <> 0 then None
  else
    let out = Buffer.create (n / 4 * 3) in
    let rec go i =
      if i >= n then Some (Buffer.contents out)
      else
        let pad =
          if clean.[i + 3] = '=' then if clean.[i + 2] = '=' then 2 else 1
          else 0
        in
        let a = val_of clean.[i] and b = val_of clean.[i + 1] in
        let c = if pad = 2 then 0 else val_of clean.[i + 2] in
        let d = if pad >= 1 then 0 else val_of clean.[i + 3] in
        if a < 0 || b < 0 || c < 0 || d < 0 then None
        else begin
          Buffer.add_char out (Char.chr ((a lsl 2) lor (b lsr 4)));
          if pad < 2 then
            Buffer.add_char out
              (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
          if pad < 1 then
            Buffer.add_char out (Char.chr (((c land 3) lsl 6) lor d));
          go (i + 4)
        end
    in
    go 0

let pem_body (text : string) : string option =
  let lines = String.split_on_char '\n' text in
  let rec collect acc = function
    | [] -> None
    | line :: rest ->
        let line = String.trim line in
        if String.length line >= 5 && String.sub line 0 5 = "-----"
           && String.length line > 10
           && String.sub line 5 3 = "END"
        then Some (String.concat "" (List.rev acc))
        else collect (line :: acc) rest
  in
  let rec seek = function
    | [] -> None
    | line :: rest ->
        let line = String.trim line in
        if String.length line >= 10 && String.sub line 0 10 = "-----BEGIN"
        then collect [] rest
        else seek rest
  in
  seek lines

(* OpenSSH ed25519 private key -> 32-byte seed.  Unencrypted
   (cipher/kdf "none") and aes256-ctr + bcrypt_pbkdf encrypted
   (PROTOCOL.key) are supported; other ciphers/algorithms are
   Unsupported (interp maps auth_keyfile failures to sci's
   access-denied code 4). *)
let parse_openssh_ed25519_seed ?(passphrase = "") (der : string) :
    string C.res =
  let magic = "openssh-key-v1\000" in
  if String.length der < String.length magic
     || String.sub der 0 (String.length magic) <> magic
  then C.err (C.Invalid "not an openssh private key")
  else
    let r = C.reader der in
    let* _ = C.get_bytes r (String.length magic) in
    let* cipher = C.get_string r in
    let* kdf = C.get_string r in
    let* kdfopts = C.get_string r in
    let* nkeys = C.get_u32 r in
    if nkeys <> 1 then C.err (C.Invalid "openssh key count")
    else
      let* _pub_blob = C.get_string r in
      let* priv_block_enc = C.get_string r in
      let* priv_block =
        if cipher = "none" && kdf = "none" then C.ok priv_block_enc
        else if cipher = "aes256-ctr" && kdf = "bcrypt" then
          if passphrase = "" then
            C.err (C.Access_denied)
          else
            let kr = C.reader kdfopts in
            let* salt = C.get_string kr in
            let* rounds = C.get_u32 kr in
            if rounds < 1 || rounds > 1000 then
              C.err (C.Invalid "bcrypt rounds")
            else if String.length priv_block_enc mod 16 <> 0 then
              C.err (C.Invalid "encrypted block length")
            else
              match
                Bcrypt.pbkdf ~sha512:Tls_server.sha512
                  ~pass:passphrase ~salt ~rounds ~keylen:48
              with
              | Error _ -> C.err (C.Invalid "bcrypt_pbkdf")
              | Ok material ->
                  C.ok
                    (Tls_server.aes_ctr_crypt
                       ~key:(String.sub material 0 32)
                       ~iv:(String.sub material 32 16)
                       priv_block_enc)
        else C.err (C.Unsupported ("openssh cipher/kdf " ^ cipher ^ "/" ^ kdf))
      in
      let pr = C.reader priv_block in
      let* check1 = C.get_u32 pr in
      let* check2 = C.get_u32 pr in
      if check1 <> check2 then C.err C.Access_denied
      else
        let* keytype = C.get_string pr in
        if keytype <> "ssh-ed25519" then
          C.err (C.Unsupported ("key type " ^ keytype))
        else
          let* _pub = C.get_string pr in
          let* priv = C.get_string pr in
          if String.length priv <> 64 then
            C.err (C.Invalid "ed25519 private length")
          else C.ok (String.sub priv 0 32)

(* PKCS#8 Ed25519 (RFC 8410): SEQ(version, SEQ(OID 1.3.101.112),
   OCTET STRING(OCTET STRING seed)). *)
let parse_pkcs8_ed25519_seed (der : string) : string C.res =
  let pos = ref 0 in
  let byte () =
    if !pos >= String.length der then raise Exit;
    let c = Char.code der.[!pos] in
    incr pos;
    c
  in
  let length () =
    let n = byte () in
    if n < 0x80 then n
    else
      let k = n land 0x7f in
      if k = 0 || k > 2 then raise Exit;
      let acc = ref 0 in
      for _ = 1 to k do
        acc := (!acc lsl 8) lor byte ()
      done;
      !acc
  in
  let tlv want =
    if byte () <> want then raise Exit;
    let len = length () in
    if !pos + len > String.length der then raise Exit;
    let body = String.sub der !pos len in
    pos := !pos + len;
    body
  in
  try
    let outer = tlv 0x30 in
    let saved = !pos in
    pos := 0;
    let _ = saved in
    (* re-parse inside outer by swapping the buffer via a sub-parse:
       simpler to walk [outer] with a fresh cursor *)
    let der = outer in
    pos := 0;
    let byte () =
      if !pos >= String.length der then raise Exit;
      let c = Char.code der.[!pos] in
      incr pos;
      c
    in
    let length () =
      let n = byte () in
      if n < 0x80 then n
      else
        let k = n land 0x7f in
        if k = 0 || k > 2 then raise Exit;
        let acc = ref 0 in
        for _ = 1 to k do
          acc := (!acc lsl 8) lor byte ()
        done;
        !acc
    in
    let tlv want =
      if byte () <> want then raise Exit;
      let len = length () in
      if !pos + len > String.length der then raise Exit;
      let body = String.sub der !pos len in
      pos := !pos + len;
      body
    in
    let _version = tlv 0x02 in
    let alg = tlv 0x30 in
    if alg <> "\006\003\042\101\160" then
      C.err (C.Unsupported "pkcs8 algorithm")
    else
      let inner = tlv 0x04 in
      if String.length inner <> 34 || inner.[0] <> '\004'
         || inner.[1] <> '\032'
      then C.err (C.Invalid "pkcs8 ed25519 inner")
      else C.ok (String.sub inner 2 32)
  with Exit -> C.err (C.Invalid "pkcs8 der")

let parse_ed25519_private_key_text ?(passphrase = "") (text : string) : string C.res =
  match pem_body text with
  | None -> C.err (C.Invalid "no pem block")
  | Some b64 -> (
      match base64_decode b64 with
      | None -> C.err (C.Invalid "pem base64")
      | Some der ->
          if String.length der >= 15
             && String.sub der 0 14 = "openssh-key-v1"
          then parse_openssh_ed25519_seed ~passphrase der
          else parse_pkcs8_ed25519_seed der)

(* ---------- generic session channel (client + server) ---------- *)

type channel = {
  ch_session : session;
  ch_local_id : int;
  ch_peer_id : int;
  ch_peer_window : int ref;
  ch_peer_max : int;
  ch_inbuf : string ref;
  ch_eof : bool ref;
  ch_closed : bool ref;
  ch_unadjusted : int ref;
  ch_in_remaining : int ref;
}

let channel_inbound (ch : channel) (data : string) : unit C.res =
  let* () = window_deduct ch.ch_in_remaining (String.length data) in
  ch.ch_inbuf := !(ch.ch_inbuf) ^ data;
  C.ok ()

let channel_adjust_sent (ch : channel) (add : int) : unit =
  ch.ch_in_remaining := !(ch.ch_in_remaining) + add

let channel_pump (ch : channel) : [ `Ok | `Closed ] C.res =
  let s = ch.ch_session in
  let* payload = recv_msg s in
  match msg_code payload with
  | 93 ->
      let r = C.reader payload in
      let* _ = C.get_u8 r in
      let* _recipient = C.get_u32 r in
      let* add = C.get_u32 r in
      window_credit ch.ch_peer_window add;
      C.ok `Ok
  | 94 ->
      let r = C.reader payload in
      let* _ = C.get_u8 r in
      let* _recipient = C.get_u32 r in
      let* data = C.get_string r in
      let* () = channel_inbound ch data in
      C.ok `Ok
  | 95 ->
      (* extended data on a generic channel: surface as data *)
      let r = C.reader payload in
      let* _ = C.get_u8 r in
      let* _recipient = C.get_u32 r in
      let* _type = C.get_u32 r in
      let* data = C.get_string r in
      let* () = channel_inbound ch data in
      C.ok `Ok
  | 96 ->
      ch.ch_eof := true;
      C.ok `Ok
  | 97 ->
      ch.ch_closed := true;
      C.ok `Closed
  | 98 ->
      let r = C.reader payload in
      let* _ = C.get_u8 r in
      let* _recipient = C.get_u32 r in
      let* _req = C.get_string r in
      let* want_reply = C.get_boolean r in
      if want_reply then
        let* () = channel_failure s ch.ch_peer_id in
        C.ok `Ok
      else C.ok `Ok
  | 90 ->
      let r = C.reader payload in
      let* _ = C.get_u8 r in
      let* _type = C.get_string r in
      let* sender = C.get_u32 r in
      let* () =
        send_packet s
          (build msg_channel_open_failure (fun b ->
               C.put_u32 b sender;
               C.put_u32 b 3;
               C.put_string b "only one session channel";
               C.put_string b ""))
      in
      C.ok `Ok
  | _ ->
      let* was_global = handle_global s payload in
      if was_global then C.ok `Ok
      else C.err (C.Net "unexpected msg on channel")

let client_open_channel (s : session) : channel C.res =
  let local_id = s.next_channel_id in
  s.next_channel_id <- local_id + 1;
  let* () =
    send_packet s
      (build msg_channel_open (fun b ->
           C.put_string b "session";
           C.put_u32 b local_id;
           C.put_u32 b our_window;
           C.put_u32 b our_max_packet))
  in
  let rec wait_open () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 91 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* recipient = C.get_u32 r in
        let* sender = C.get_u32 r in
        let* window = C.get_u32 r in
        let* max_packet = C.get_u32 r in
        if recipient <> local_id then
          C.err (C.Net "channel id mismatch")
        else
          C.ok
            { ch_session = s; ch_local_id = local_id;
              ch_peer_id = sender; ch_peer_window = ref window;
              ch_peer_max = max_packet; ch_inbuf = ref "";
              ch_eof = ref false; ch_closed = ref false;
              ch_unadjusted = ref 0; ch_in_remaining = ref our_window }
    | 92 -> C.err (C.Io "channel open refused")
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_open ()
        else C.err (C.Net "unexpected msg during channel open")
  in
  wait_open ()

let server_accept_channel (s : session) : channel C.res =
  let local_id = s.next_channel_id in
  s.next_channel_id <- local_id + 1;
  let rec wait_open () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 90 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* chan_type = C.get_string r in
        let* sender = C.get_u32 r in
        let* window = C.get_u32 r in
        let* max_packet = C.get_u32 r in
        if chan_type <> "session" then
          let* () =
            send_packet s
              (build msg_channel_open_failure (fun b ->
                   C.put_u32 b sender;
                   C.put_u32 b 3;
                   C.put_string b "only session channels";
                   C.put_string b ""))
          in
          wait_open ()
        else
          let* () =
            send_packet s
              (build msg_channel_open_confirmation (fun b ->
                   C.put_u32 b sender;
                   C.put_u32 b local_id;
                   C.put_u32 b our_window;
                   C.put_u32 b our_max_packet))
          in
          C.ok
            { ch_session = s; ch_local_id = local_id;
              ch_peer_id = sender; ch_peer_window = ref window;
              ch_peer_max = max_packet; ch_inbuf = ref "";
              ch_eof = ref false; ch_closed = ref false;
              ch_unadjusted = ref 0; ch_in_remaining = ref our_window }
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_open ()
        else C.err (C.Net "expected channel open")
  in
  wait_open ()

(* Client channel request with want-reply; data arriving before the
   reply is buffered into the channel. *)
let channel_request (ch : channel) ~(request : string)
    ~(extra : Buffer.t -> unit) : unit C.res =
  let s = ch.ch_session in
  let* () =
    send_packet s
      (build msg_channel_request (fun b ->
           C.put_u32 b ch.ch_peer_id;
           C.put_string b request;
           C.put_boolean b true;
           extra b))
  in
  let rec wait_reply () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 99 -> C.ok ()
    | 100 -> C.err (C.Io ("channel request refused: " ^ request))
    | 94 | 95 | 93 | 96 ->
        (* re-dispatch through the pump by hand: only data matters *)
        if msg_code payload = 94 || msg_code payload = 95 then begin
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* _recipient = C.get_u32 r in
          let* () =
            if msg_code payload = 95 then
              let* _t = C.get_u32 r in
              C.ok ()
            else C.ok ()
          in
          let* data = C.get_string r in
          let* () = channel_inbound ch data in
          wait_reply ()
        end
        else if msg_code payload = 93 then begin
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* _recipient = C.get_u32 r in
          let* add = C.get_u32 r in
          window_credit ch.ch_peer_window add;
          wait_reply ()
        end
        else begin
          ch.ch_eof := true;
          wait_reply ()
        end
    | 97 -> C.err (C.Io "channel closed during request")
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then wait_reply ()
        else C.err (C.Net "unexpected msg during channel request")
  in
  wait_reply ()

(* Server: next channel request; returns request name and the raw
   remainder reader positioned after want-reply. *)
let server_channel_request (ch : channel)
    : (string * C.reader * bool) C.res =
  let s = ch.ch_session in
  let rec go () =
    let* payload = recv_msg s in
    match msg_code payload with
    | 98 ->
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* _recipient = C.get_u32 r in
        let* req = C.get_string r in
        let* want_reply = C.get_boolean r in
        C.ok (req, r, want_reply)
    | 94 | 95 | 93 | 96 ->
        (* data before request (stdin): buffer/discard via pump logic *)
        if msg_code payload = 94 || msg_code payload = 95 then begin
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* _recipient = C.get_u32 r in
          let* () =
            if msg_code payload = 95 then
              let* _t = C.get_u32 r in
              C.ok ()
            else C.ok ()
          in
          let* data = C.get_string r in
          let* () = channel_inbound ch data in
          go ()
        end
        else if msg_code payload = 93 then begin
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* _recipient = C.get_u32 r in
          let* add = C.get_u32 r in
          window_credit ch.ch_peer_window add;
          go ()
        end
        else begin
          ch.ch_eof := true;
          go ()
        end
    | 97 -> C.err (C.Io "channel closed before request")
    | _ ->
        let* was_global = handle_global s payload in
        if was_global then go ()
        else C.err (C.Net "expected channel request")
  in
  go ()

let channel_reply (ch : channel) ~(success : bool) : unit C.res =
  send_packet ch.ch_session
    (build
       (if success then msg_channel_success else msg_channel_failure)
       (fun b -> C.put_u32 b ch.ch_peer_id))

let channel_write_data (ch : channel) (data : string) : unit C.res =
  let s = ch.ch_session in
  let chunk_cap = min ch.ch_peer_max our_max_packet - 9 in
  if chunk_cap <= 0 then C.err (C.Net "peer max packet too small")
  else
    let rec go off =
      if off >= String.length data then C.ok ()
      else if !(ch.ch_peer_window) <= 0 then
        let* st = channel_pump ch in
        match st with
        | `Closed -> C.err (C.Io "channel closed by peer mid-write")
        | `Ok -> go off
      else
        let n =
          min (String.length data - off)
            (min chunk_cap !(ch.ch_peer_window))
        in
        let chunk = String.sub data off n in
        let* () =
          send_packet s
            (build msg_channel_data (fun b ->
                 C.put_u32 b ch.ch_peer_id;
                 C.put_string b chunk))
        in
        ch.ch_peer_window := !(ch.ch_peer_window) - n;
        go (off + n)
    in
    go 0

let channel_read_exactly (ch : channel) (n : int) : string C.res =
  let rec go () =
    if String.length !(ch.ch_inbuf) >= n then begin
      let out = String.sub !(ch.ch_inbuf) 0 n in
      ch.ch_inbuf :=
        String.sub !(ch.ch_inbuf) n (String.length !(ch.ch_inbuf) - n);
      ch.ch_unadjusted := !(ch.ch_unadjusted) + n;
      if !(ch.ch_unadjusted) >= 512 * 1024 then begin
        let add = !(ch.ch_unadjusted) in
        ch.ch_unadjusted := 0;
        channel_adjust_sent ch add;
        let* () =
          send_window_adjust ch.ch_session ch.ch_peer_id add
        in
        C.ok out
      end
      else C.ok out
    end
    else if !(ch.ch_eof) || !(ch.ch_closed) then
      C.err (C.Io "channel eof")
    else
      let* st = channel_pump ch in
      match st with `Ok -> go () | `Closed -> go ()
  in
  go ()

let channel_close (ch : channel) : unit =
  if not !(ch.ch_closed) then begin
    ch.ch_closed := true;
    ignore
      (send_packet ch.ch_session
         (build msg_channel_eof (fun b -> C.put_u32 b ch.ch_peer_id)));
    ignore
      (send_packet ch.ch_session
         (build msg_channel_close (fun b ->
              C.put_u32 b ch.ch_peer_id)))
  end

(* ---------- SFTP v3 client (draft-ietf-secsh-filexfer-02) ---------- *)

type sftp = { sftp_channel : channel; sftp_next_id : int ref }

let sftp_send (sf : sftp) (payload : string) : unit C.res =
  let b = Buffer.create (String.length payload + 4) in
  C.put_u32 b (String.length payload);
  Buffer.add_string b payload;
  channel_write_data sf.sftp_channel (Buffer.contents b)

let sftp_recv (sf : sftp) : string C.res =
  let* len_str = channel_read_exactly sf.sftp_channel 4 in
  let r = C.reader len_str in
  let* len = C.get_u32 r in
  if len < 1 || len > 1024 * 1024 then
    C.err (C.Io "sftp packet length")
  else channel_read_exactly sf.sftp_channel len

let sftp_call (sf : sftp) ~(typ : int) ~(extra : Buffer.t -> unit)
    : (int * C.reader) C.res =
  let id = !(sf.sftp_next_id) in
  sf.sftp_next_id := id + 1;
  let payload =
    build typ (fun b ->
        C.put_u32 b id;
        extra b)
  in
  let* () = sftp_send sf payload in
  let* resp = sftp_recv sf in
  let r = C.reader resp in
  let* rtyp = C.get_u8 r in
  let* rid = C.get_u32 r in
  if rid <> id then C.err (C.Io "sftp response id mismatch")
  else C.ok (rtyp, r)

let sftp_status_code (r : C.reader) : int =
  match C.get_u32 r with Ok code -> code | Error _ -> -1

let sftp_open_session (s : session) : sftp C.res =
  let* ch = client_open_channel s in
  let* () =
    channel_request ch ~request:"subsystem" ~extra:(fun b ->
        C.put_string b "sftp")
  in
  let sf = { sftp_channel = ch; sftp_next_id = ref 1 } in
  let init =
    build 1 (fun b -> C.put_u32 b 3 (* version 3 *))
  in
  let* () = sftp_send sf init in
  let* resp = sftp_recv sf in
  let r = C.reader resp in
  let* typ = C.get_u8 r in
  if typ <> 2 then C.err (C.Io "sftp version response")
  else
    let* _version = C.get_u32 r in
    C.ok sf

let sftp_open_file (sf : sftp) ~(path : string) ~(flags : int)
    : string C.res =
  let* typ, r =
    sftp_call sf ~typ:3 ~extra:(fun b ->
        C.put_string b path;
        C.put_u32 b flags;
        C.put_u32 b 0 (* attrs flags *))
  in
  if typ = 102 then C.get_string r
  else if typ = 101 then
    C.err (C.Io (Printf.sprintf "sftp open status %d" (sftp_status_code r)))
  else C.err (C.Io "sftp open response")

let sftp_close_handle (sf : sftp) (handle : string) : unit =
  ignore
    (sftp_call sf ~typ:4 ~extra:(fun b -> C.put_string b handle))

let sftp_read_file (sf : sftp) ~(path : string) : string C.res =
  let* handle = sftp_open_file sf ~path ~flags:1 in
  let out = Buffer.create 8192 in
  let rec go offset =
    let* typ, r =
      sftp_call sf ~typ:5 ~extra:(fun b ->
          C.put_string b handle;
          (* uint64 offset *)
          C.put_u32 b (offset lsr 32);
          C.put_u32 b (offset land 0xffffffff);
          C.put_u32 b 32768)
    in
    if typ = 103 then
      let* data = C.get_string r in
      if Buffer.length out + String.length data > exec_capture_cap then
        C.err (C.Io "sftp read exceeds 64MiB cap")
      else begin
        Buffer.add_string out data;
        if data = "" then C.ok (Buffer.contents out)
        else go (offset + String.length data)
      end
    else if typ = 101 then
      let code = sftp_status_code r in
      if code = 1 (* EOF *) then C.ok (Buffer.contents out)
      else C.err (C.Io (Printf.sprintf "sftp read status %d" code))
    else C.err (C.Io "sftp read response")
  in
  let result = go 0 in
  sftp_close_handle sf handle;
  result

let sftp_write_file (sf : sftp) ~(path : string) ~(data : string)
    : unit C.res =
  (* WRITE|CREAT|TRUNC, sci flags *)
  let* handle =
    sftp_open_file sf ~path ~flags:(0x2 lor 0x8 lor 0x10)
  in
  let rec go offset =
    if offset >= String.length data then C.ok ()
    else
      let n = min 32768 (String.length data - offset) in
      let chunk = String.sub data offset n in
      let* typ, r =
        sftp_call sf ~typ:6 ~extra:(fun b ->
            C.put_string b handle;
            C.put_u32 b (offset lsr 32);
            C.put_u32 b (offset land 0xffffffff);
            C.put_string b chunk)
      in
      if typ = 101 && sftp_status_code r = 0 then go (offset + n)
      else if typ = 101 then
        C.err (C.Io "sftp write status")
      else C.err (C.Io "sftp write response")
  in
  let result = go 0 in
  sftp_close_handle sf handle;
  result

let sftp_stat (sf : sftp) ~(path : string) : (int64 * bool) C.res =
  let* typ, r =
    sftp_call sf ~typ:16 ~extra:(fun b -> C.put_string b path)
  in
  if typ = 101 then
    let _code = sftp_status_code r in
    C.err C.Not_found
  else if typ <> 104 then C.err (C.Io "sftp stat response")
  else
    let* flags = C.get_u32 r in
    let size = ref 0L in
    let perm = ref 0 in
    let* () =
      if flags land 1 <> 0 then
        let* hi = C.get_u32 r in
        let* lo = C.get_u32 r in
        size :=
          Int64.logor (Int64.shift_left (Int64.of_int hi) 32)
            (Int64.of_int lo);
        C.ok ()
      else C.ok ()
    in
    let* () =
      if flags land 2 <> 0 then
        let* _uid = C.get_u32 r in
        let* _gid = C.get_u32 r in
        C.ok ()
      else C.ok ()
    in
    let* () =
      if flags land 4 <> 0 then
        let* p = C.get_u32 r in
        perm := p;
        C.ok ()
      else C.ok ()
    in
    C.ok (!size, !perm land 0o170000 = 0o040000)

(* ---------- server pending-message state machine (sci
   sa_ssh_server.zig surface) ----------

   Unlike the callback shapes above, the sci server API exposes one
   pending auth message at a time: auth_next blocks until a password
   or publickey attempt arrives (none / other methods are answered
   with a failure listing password,publickey and pumping continues,
   matching libssh message_reply_default), then auth_accept /
   auth_deny resolve exactly that message.  Accepting a publickey
   query (state 0) sends PK_OK; accepting a signed attempt
   (state 1, signature already verified here) or a password sends
   auth success.  channel_exec pumps channel requests on the
   session's accepted channel: exec/shell are reported, pty/env and
   other requests are accepted and pumping continues (sci). *)

type server_bind = { sb_fd : Unix.file_descr; sb_host_seed : string }

type pending_auth = {
  pa_kind : int; (* 1 password, 2 publickey *)
  pa_user : string;
  pa_secret : string; (* password, or base64 key blob *)
  pa_state : int; (* publickey: 0 query, 1 signed; password: 0 *)
  pa_alg : string;
  pa_blob : string;
}

type server_session = {
  ss_sess : session;
  mutable ss_service_started : bool;
  mutable ss_pending : pending_auth option;
  mutable ss_authed : bool;
  mutable ss_channel : channel option;
  mutable ss_auth_attempts : int;
  mutable ss_global_count : int;
}

let server_listen (prims : prims) ~(addr : string) ~(port : int)
    ~(hostkey_path : string) : server_bind C.res =
  ignore prims;
  if port < 0 || port > 65535 then
    C.err (C.Invalid "port out of range")
  else
    let text =
      try
        let ic = open_in_bin hostkey_path in
        let len = in_channel_length ic in
        if len > 1024 * 1024 then begin
          close_in ic;
          None
        end
        else begin
          let buf = Bytes.create len in
          really_input ic buf 0 len;
          close_in ic;
          Some (Bytes.to_string buf)
        end
      with _ -> None
    in
    match text with
    | None -> C.err (C.Io "cannot read hostkey")
    | Some text -> (
        match parse_ed25519_private_key_text text with
        | Error _ -> C.err (C.Io "bad hostkey (unencrypted ed25519 only)")
        | Ok seed -> (
            match listen_tcp ~addr ~port ~backlog:16 with
            | Ok fd -> C.ok { sb_fd = fd; sb_host_seed = seed }
            | Error _ as e -> e))

let server_bind_close (b : server_bind) : unit =
  try Unix.close b.sb_fd with Unix.Unix_error _ -> ()

let server_accept (prims : prims) (b : server_bind) :
    server_session C.res =
  let* fd = accept_one b.sb_fd in
  match handshake_server prims fd ~host_seed:b.sb_host_seed () with
  | Ok sess ->
      C.ok
        { ss_sess = sess; ss_service_started = false; ss_pending = None;
          ss_authed = false; ss_channel = None; ss_auth_attempts = 0;
          ss_global_count = 0 }
  | Error _ as e -> e

let server_auth_failure (ss : server_session) : unit C.res =
  send_packet ss.ss_sess
    (auth_failure_payload [ "password"; "publickey" ])

let server_auth_next (ss : server_session) : pending_auth C.res =
  if ss.ss_pending <> None then
    C.err (C.Invalid "auth message already pending")
  else if ss.ss_authed then C.err (C.Io "already authenticated")
  else
    let s = ss.ss_sess in
    let rec ensure_service () =
      if ss.ss_service_started then C.ok ()
      else
        let* payload = recv_msg s in
        if msg_code payload = C.msg_service_request then
          let r = C.reader payload in
          let* _ = C.get_u8 r in
          let* service = C.get_string r in
          if service <> "ssh-userauth" then
            C.err (C.Net ("unknown service " ^ service))
          else begin
            ss.ss_service_started <- true;
            send_packet s
              (build C.msg_service_accept (fun b ->
                   C.put_string b "ssh-userauth"))
          end
        else
          let* was_global = handle_global s payload in
          if was_global then begin
            ss.ss_global_count <- ss.ss_global_count + 1;
            if ss.ss_global_count > 100 then
              C.err (C.Net "global request flood")
            else ensure_service ()
          end
          else C.err (C.Net "expected service request")
    in
    let* () = ensure_service () in
    let rec loop () =
      let* payload = recv_msg s in
      if msg_code payload <> msg_userauth_request then
        let* was_global = handle_global s payload in
        if was_global then begin
          ss.ss_global_count <- ss.ss_global_count + 1;
          if ss.ss_global_count > 100 then
            C.err (C.Net "global request flood")
          else loop ()
        end
        else C.err (C.Io "expected userauth request")
      else if begin
        ss.ss_auth_attempts <- ss.ss_auth_attempts + 1;
        ss.ss_auth_attempts > 20
      end then
        C.err C.Access_denied (* too many auth attempts *)
      else
        let r = C.reader payload in
        let* _ = C.get_u8 r in
        let* user = C.get_string r in
        let* _service = C.get_string r in
        let* method_ = C.get_string r in
        if method_ = "password" then
          let* change = C.get_boolean r in
          if change then
            let* () = server_auth_failure ss in
            loop ()
          else
            let* password = C.get_string r in
            let pa =
              { pa_kind = 1; pa_user = user; pa_secret = password;
                pa_state = 0; pa_alg = ""; pa_blob = "" }
            in
            ss.ss_pending <- Some pa;
            C.ok pa
        else if method_ = "publickey" then
          let* has_sig = C.get_boolean r in
          let* alg = C.get_string r in
          let* blob = C.get_string r in
          if alg <> "ssh-ed25519" then
            let* () = server_auth_failure ss in
            loop ()
          else if not has_sig then
            let pa =
              { pa_kind = 2; pa_user = user;
                pa_secret = C.base64_encode blob; pa_state = 0;
                pa_alg = alg; pa_blob = blob }
            in
            ss.ss_pending <- Some pa;
            C.ok pa
          else
            let* sig_blob = C.get_string r in
            let verified =
              match
                ( parse_ed25519_blob blob,
                  C.parse_signature_blob sig_blob,
                  publickey_auth_data s ~user ~blob )
              with
              | Ok pub, Ok (sig_alg, sig_bytes), Ok data ->
                  sig_alg = "ssh-ed25519"
                  && String.length sig_bytes = 64
                  && s.prims.ed25519_verify ~pub data sig_bytes
              | _ -> false
            in
            if not verified then
              (* bad signature never reaches the pending slot *)
              let* () = server_auth_failure ss in
              loop ()
            else
              let pa =
                { pa_kind = 2; pa_user = user;
                  pa_secret = C.base64_encode blob; pa_state = 1;
                  pa_alg = alg; pa_blob = blob }
              in
              ss.ss_pending <- Some pa;
              C.ok pa
        else
          (* none / keyboard-interactive / others: default failure *)
          let* () = server_auth_failure ss in
          loop ()
    in
    loop ()

let server_auth_accept (ss : server_session) : unit C.res =
  match ss.ss_pending with
  | None -> C.err (C.Invalid "no pending auth message")
  | Some pa ->
      ss.ss_pending <- None;
      if pa.pa_kind = 2 && pa.pa_state = 0 then
        send_packet ss.ss_sess
          (build msg_userauth_info (fun b ->
               C.put_string b pa.pa_alg;
               C.put_string b pa.pa_blob))
      else
        let* () =
          send_packet ss.ss_sess
            (build msg_userauth_success (fun _ -> ()))
        in
        ss.ss_authed <- true;
        clear_deadline ss.ss_sess;
        C.ok ()

let server_auth_deny (ss : server_session) : unit C.res =
  match ss.ss_pending with
  | None -> C.err (C.Invalid "no pending auth message")
  | Some _ ->
      ss.ss_pending <- None;
      server_auth_failure ss

let server_channel_accept (ss : server_session) : channel C.res =
  if not ss.ss_authed then C.err (C.Io "not authenticated")
  else
    let* ch = server_accept_channel ss.ss_sess in
    ss.ss_channel <- Some ch;
    C.ok ch

(* Returns (kind, command): kind 1 exec, 2 shell (command ""). *)
let server_channel_exec (ss : server_session) : (int * string) C.res =
  match ss.ss_channel with
  | None -> C.err (C.Invalid "no accepted channel")
  | Some ch ->
      let pumped = ref 0 in
      let rec loop () =
        let* req, r, want_reply = server_channel_request ch in
        if req = "exec" then
          let* command = C.get_string r in
          let* () =
            if want_reply then channel_reply ch ~success:true
            else C.ok ()
          in
          C.ok (1, command)
        else if req = "shell" then
          let* () =
            if want_reply then channel_reply ch ~success:true
            else C.ok ()
          in
          C.ok (2, "")
        else
          (* pty-req / env / subsystem / others: accept and pump *)
          let* () =
            if want_reply then channel_reply ch ~success:true
            else C.ok ()
          in
          incr pumped;
          if !pumped > 100 then C.err (C.Net "channel request flood")
          else loop ()
      in
      loop ()

let channel_write_stream (ch : channel) ~(stream : int)
    (data : string) : int C.res =
  if stream <> 1 then
    let* () = channel_write_data ch data in
    C.ok (String.length data)
  else
    (* extended data (stderr), same window discipline *)
    let s = ch.ch_session in
    let chunk_cap = min ch.ch_peer_max our_max_packet - 13 in
    if chunk_cap <= 0 then C.err (C.Net "peer max packet too small")
    else
      let rec go off =
        if off >= String.length data then C.ok (String.length data)
        else if !(ch.ch_peer_window) <= 0 then
          let* st = channel_pump ch in
          match st with
          | `Closed -> C.err (C.Io "channel closed by peer mid-write")
          | `Ok -> go off
        else
          let n =
            min (String.length data - off)
              (min chunk_cap !(ch.ch_peer_window))
          in
          let chunk = String.sub data off n in
          let* () =
            send_packet s
              (build msg_channel_extended_data (fun b ->
                   C.put_u32 b ch.ch_peer_id;
                   C.put_u32 b 1;
                   C.put_string b chunk))
          in
          ch.ch_peer_window := !(ch.ch_peer_window) - n;
          go (off + n)
      in
      go 0

(* One read: buffered data first, else pump a single message.
   EOF/close surfaces as "" (sci SSH_EOF -> ok, out_read 0). *)
let channel_read_some (ch : channel) ~(cap : int) : string C.res =
  if cap <= 0 then C.ok ""
  else
    let take () =
      let n = min cap (String.length !(ch.ch_inbuf)) in
      let out = String.sub !(ch.ch_inbuf) 0 n in
      ch.ch_inbuf :=
        String.sub !(ch.ch_inbuf) n
          (String.length !(ch.ch_inbuf) - n);
      ch.ch_unadjusted := !(ch.ch_unadjusted) + n;
      if !(ch.ch_unadjusted) >= 512 * 1024 then begin
        let add = !(ch.ch_unadjusted) in
        ch.ch_unadjusted := 0;
        channel_adjust_sent ch add;
        match send_window_adjust ch.ch_session ch.ch_peer_id add with
        | Ok () -> C.ok out
        | Error _ as e -> e
      end
      else C.ok out
    in
    let rec go () =
      if !(ch.ch_inbuf) <> "" then take ()
      else if !(ch.ch_eof) || !(ch.ch_closed) then C.ok ""
      else
        let* st = channel_pump ch in
        match st with `Ok -> go () | `Closed -> go ()
    in
    go ()

let channel_send_exit (ch : channel) ~(exit_code : int) : unit C.res =
  send_packet ch.ch_session
    (build msg_channel_request (fun b ->
         C.put_u32 b ch.ch_peer_id;
         C.put_string b "exit-status";
         C.put_boolean b false;
         C.put_u32 b exit_code))

let server_session_close (ss : server_session) : unit =
  ss.ss_pending <- None;
  disconnect ss.ss_sess
