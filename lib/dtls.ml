let version = 0xfefd

type record = {
  content_type : int;
  epoch : int;
  seq : int64;
  fragment : string;
}

let u16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff))

let u24 n =
  String.init 3 (fun i -> Char.chr ((n lsr (8 * (2 - i))) land 0xff))

let seq48 s =
  String.init 6 (fun i ->
      Char.chr
        (Int64.to_int
           (Int64.logand (Int64.shift_right_logical s (8 * (5 - i))) 0xffL)))

let get_u16 s o = (Char.code s.[o] lsl 8) lor Char.code s.[o + 1]

let get_u24 s o =
  (Char.code s.[o] lsl 16) lor (Char.code s.[o + 1] lsl 8)
  lor Char.code s.[o + 2]

let encode_record r =
  String.make 1 (Char.chr (r.content_type land 0xff))
  ^ u16 version ^ u16 r.epoch ^ seq48 r.seq
  ^ u16 (String.length r.fragment)
  ^ r.fragment

let decode_record s =
  if String.length s < 13 then None
  else if get_u16 s 1 <> version && get_u16 s 1 <> 0xfeff then None
  else
    let len = get_u16 s 11 in
    if String.length s < 13 + len then None
    else
      let seq = ref 0L in
      for i = 0 to 5 do
        seq :=
          Int64.logor (Int64.shift_left !seq 8)
            (Int64.of_int (Char.code s.[5 + i]))
      done;
      Some
        ( {
            content_type = Char.code s.[0];
            epoch = get_u16 s 3;
            seq = !seq;
            fragment = String.sub s 13 len;
          },
          13 + len )

type handshake = {
  msg_type : int;
  total_len : int;
  msg_seq : int;
  frag_offset : int;
  body : string;
}

let encode_handshake h =
  String.make 1 (Char.chr (h.msg_type land 0xff))
  ^ u24 h.total_len ^ u16 h.msg_seq ^ u24 h.frag_offset
  ^ u24 (String.length h.body)
  ^ h.body

let decode_handshake s =
  if String.length s < 12 then None
  else
    let frag_len = get_u24 s 9 in
    if String.length s < 12 + frag_len then None
    else
      Some
        {
          msg_type = Char.code s.[0];
          total_len = get_u24 s 1;
          msg_seq = get_u16 s 4;
          frag_offset = get_u24 s 6;
          body = String.sub s 12 frag_len;
        }

type reassembler = {
  total : int;
  buf : Bytes.t;
  seen : bool array;
  mutable count : int;
}

let reassembler_create ~total_len =
  {
    total = total_len;
    buf = Bytes.make total_len '\x00';
    seen = Array.make total_len false;
    count = 0;
  }

let reassembler_add r ~offset frag =
  let n = String.length frag in
  if offset < 0 || offset + n > r.total then r.count >= r.total
  else begin
    for i = 0 to n - 1 do
      if not r.seen.(offset + i) then begin
        r.seen.(offset + i) <- true;
        r.count <- r.count + 1
      end;
      Bytes.set r.buf (offset + i) frag.[i]
    done;
    r.count >= r.total
  end

let reassembler_body r =
  if r.count >= r.total then Some (Bytes.to_string r.buf) else None

(* TLS 1.2 PRF hash follows the cipher suite: AES-128-GCM suites
   (0xc02b/0xc02f) use SHA256, AES-256-GCM suites (0xc02c/0xc030)
   use SHA384 (RFC 5288). *)
type prf_hash = Sha256 | Sha384

let hash_fn = function Sha256 -> Tls_server.sha256 | Sha384 -> Tls_server.sha384
let hash_block = function Sha256 -> 64 | Sha384 -> 128

let hmac hash ~key msg =
  let digest = hash_fn hash in
  let block = hash_block hash in
  let key = if String.length key > block then digest key else key in
  let padded = key ^ String.make (block - String.length key) '\x00' in
  let xor c =
    String.map (fun ch -> Char.chr (Char.code ch lxor c)) padded
  in
  digest (xor 0x5c ^ digest (xor 0x36 ^ msg))

let hmac_sha256 ~key msg = hmac Sha256 ~key msg

let prf hash ~secret ~label ~seed len =
  let seed = label ^ seed in
  let rec loop a acc have =
    if have >= len then String.sub acc 0 len
    else
      let a = hmac hash ~key:secret a in
      let out = hmac hash ~key:secret (a ^ seed) in
      loop a (acc ^ out) (have + String.length out)
  in
  if len <= 0 then "" else loop seed "" 0

let master_secret hash ~pre_master ~client_random ~server_random =
  prf hash ~secret:pre_master ~label:"master secret"
    ~seed:(client_random ^ server_random) 48

type key_block = {
  client_write_key : string;
  server_write_key : string;
  client_write_iv : string;
  server_write_iv : string;
}

let key_block hash ~master ~client_random ~server_random ~key_len =
  let raw =
    prf hash ~secret:master ~label:"key expansion"
      ~seed:(server_random ^ client_random)
      ((2 * key_len) + 8)
  in
  {
    client_write_key = String.sub raw 0 key_len;
    server_write_key = String.sub raw key_len key_len;
    client_write_iv = String.sub raw (2 * key_len) 4;
    server_write_iv = String.sub raw ((2 * key_len) + 4) 4;
  }

let cookie_make ~secret ~client_addr ~params =
  hmac_sha256 ~key:secret (client_addr ^ "\x00" ^ params)

let cookie_verify ~secret ~client_addr ~params cookie =
  let want = cookie_make ~secret ~client_addr ~params in
  if String.length cookie <> String.length want then false
  else
    let diff = ref 0 in
    String.iteri
      (fun i c -> diff := !diff lor (Char.code c lxor Char.code want.[i]))
      cookie;
    !diff = 0

let aead_nonce ~salt ~epoch ~seq = salt ^ u16 epoch ^ seq48 seq

let aead_additional_data r ~plaintext_len =
  u16 r.epoch ^ seq48 r.seq
  ^ String.make 1 (Char.chr (r.content_type land 0xff))
  ^ u16 version ^ u16 plaintext_len

(* ---- DTLS 1.2 server session (RFC 6347 + RFC 5288 AEAD) ----

   Native replacement for sci's OpenSSL-backed sa_std_dtls_server_*
   surface (sci src/runtime/sa_dtls.zig): ECDHE P-256 with
   AES-128-GCM-SHA256 / AES-256-GCM-SHA384 (ECDHE-RSA 0xc02f/0xc030,
   ECDHE-ECDSA 0xc02b/0xc02c; PRF hash per RFC 5288), stateless
   HelloVerifyRequest cookie, retransmitted-flight tolerance, and
   app-data read/write/close. The UDP fd stays caller-owned
   (sci BIO_NOCLOSE): [close] sends close_notify but never closes
   the fd. Certificate key kinds: RSA (0401/0501/0601), RSA-PSS
   (0809/080a/080b), ECDSA P-256 (0403) / P-384 (0503), Ed25519
   (0807, ECDHE-ECDSA suites). Non-GCM suites fail accept with -5.
   Status codes mirror sci: 0 ok, -5 io, -22 invalid. *)

exception Dtls_fail of int

let dtls_debug =
  match Sys.getenv_opt "SA_DTLS_DEBUG" with Some _ -> true | None -> false

let dbg fmt =
  if dtls_debug then Printf.eprintf ("dtls: " ^^ fmt ^^ "\n%!")
  else Printf.ifprintf stderr fmt

let dtls_fail code = raise (Dtls_fail code)

type session = {
  d_fd : Unix.file_descr;
  mutable d_peer : Unix.sockaddr option;
  d_key_r : string;
  d_iv_r : string;
  d_key_w : string;
  d_iv_w : string;
  mutable d_seq_w : int64; (* epoch 1 write sequence *)
  mutable d_seq_r_max : int64; (* highest epoch 1 seq accepted *)
  mutable d_plain : string; (* decrypted leftover *)
  mutable d_dead : bool;
  d_final_flight : string; (* CCS + Finished, for retransmits *)
  mutable d_connected : bool;
}

let get_u8 s i = Char.code s.[i]

let parse_client_hello body =
  (* body after handshake header *)
  let n = String.length body in
  let need cond = if not cond then dtls_fail (-5) in
  need (n >= 34);
  let version = get_u16 body 0 in
  need (version = 0xfefd || version = 0xfeff);
  let random = String.sub body 2 32 in
  let pos = ref 34 in
  let vec8 () =
    need (!pos < n);
    let len = get_u8 body !pos in
    need (!pos + 1 + len <= n);
    let v = String.sub body (!pos + 1) len in
    pos := !pos + 1 + len;
    v
  in
  let _session_id = vec8 () in
  let cookie = vec8 () in
  need (!pos + 2 <= n);
  let cipher_len = get_u16 body !pos in
  need (cipher_len mod 2 = 0 && !pos + 2 + cipher_len <= n);
  let ciphers =
    List.init (cipher_len / 2) (fun i -> get_u16 body (!pos + 2 + (2 * i)))
  in
  pos := !pos + 2 + cipher_len;
  let _compression = vec8 () in
  let sigalgs = ref [] in
  let groups = ref [] in
  if !pos + 2 <= n then begin
    let ext_total = get_u16 body !pos in
    pos := !pos + 2;
    let ext_end = min n (!pos + ext_total) in
    while !pos + 4 <= ext_end do
      let typ = get_u16 body !pos in
      let len = get_u16 body (!pos + 2) in
      let data_start = !pos + 4 in
      if data_start + len > ext_end then dtls_fail (-5);
      let data = String.sub body data_start len in
      (match typ with
       | 13 (* signature_algorithms *) ->
           if len >= 2 then begin
             let list_len = get_u16 data 0 in
             let cnt = min list_len (len - 2) / 2 in
             sigalgs := List.init cnt (fun i -> get_u16 data (2 + (2 * i)))
           end
       | 10 (* supported_groups *) ->
           if len >= 2 then begin
             let list_len = get_u16 data 0 in
             let cnt = min list_len (len - 2) / 2 in
             groups := List.init cnt (fun i -> get_u16 data (2 + (2 * i)))
           end
       | _ -> ());
      pos := data_start + len
    done
  end;
  (random, cookie, ciphers, !sigalgs, !groups)

let hs_msg typ msg_seq body =
  encode_handshake
    { msg_type = typ; total_len = String.length body; msg_seq;
      frag_offset = 0; body }

let accept_fd ctx fd ~rng =
  let peer = ref None in
  let connected = ref false in
  let epoch0_seq = ref 0L in
  let send_datagram data =
    (* connect+send rather than sendto: some sandboxes EPERM sendto
       on unconnected UDP sockets *)
    (match !peer with
     | Some addr when not !connected ->
         Unix.connect fd addr;
         connected := true
     | _ -> ());
    let sent =
      Unix.send fd (Bytes.of_string data) 0 (String.length data) []
    in
    if sent <= 0 then dtls_fail (-5)
  in
  let recv_records timeout =
    match Unix.select [ fd ] [] [] timeout with
    | [], _, _ -> []
    | _ ->
        let buf = Bytes.make 65536 '\000' in
        let (n, addr) = Unix.recvfrom fd buf 0 65536 [] in
        if n <= 0 then dtls_fail (-5);
        peer := Some addr;
        dbg "datagram %d bytes" n;
        let data = Bytes.sub_string buf 0 n in
        let rec loop off acc =
          if off >= n then List.rev acc
          else
            match decode_record (String.sub data off (n - off)) with
            | None -> List.rev acc
            | Some (r, used) -> loop (off + used) (r :: acc)
        in
        loop 0 []
  in
  (* handshake fragment reassembly keyed by msg_seq *)
  let fragments : (int, int * reassembler) Hashtbl.t = Hashtbl.create 4 in
  let complete_handshake (r : record) =
    (* returns (msg_type, msg_seq, body) list for completed messages;
       a record may carry several handshake messages *)
    let rec loop off acc =
      if off >= String.length r.fragment then List.rev acc
      else
        match
          decode_handshake
            (String.sub r.fragment off (String.length r.fragment - off))
        with
        | None -> List.rev acc
        | Some h ->
            let used = 12 + String.length h.body in
            let acc =
              if h.total_len > 65536 then acc
              else if h.frag_offset = 0
                      && String.length h.body = h.total_len
              then (h.msg_type, h.msg_seq, h.body) :: acc
              else begin
                let re =
                  match Hashtbl.find_opt fragments h.msg_seq with
                  | Some (t, re) when t = h.msg_type -> re
                  | _ ->
                      let re = reassembler_create ~total_len:h.total_len in
                      Hashtbl.replace fragments h.msg_seq (h.msg_type, re);
                      re
                in
                if reassembler_add re ~offset:h.frag_offset h.body then
                  match reassembler_body re with
                  | Some body -> (h.msg_type, h.msg_seq, body) :: acc
                  | None -> acc
                else acc
              end
            in
            loop (off + used) acc
    in
    loop 0 []
  in
  try
    if not (Tls_server.ctx_key_matches ctx) then dtls_fail (-5);
    let cookie_secret = rng 32 in
    (* phase 1: ClientHello + cookie exchange *)
    let client_hello = ref None in
    let attempts = ref 0 in
    while !client_hello = None do
      incr attempts;
      if !attempts > 60 then dtls_fail (-5);
      let records = recv_records 2.0 in
      List.iter
        (fun r ->
          if r.content_type = 21 && r.epoch = 0 then dtls_fail (-5);
          if r.content_type = 22 && r.epoch = 0 then
            List.iter
              (fun (typ, _seq, body) ->
                if typ = 1 && !client_hello = None then begin
                  let (crandom, cookie, ciphers, sigalgs, groups) =
                    parse_client_hello body
                  in
                  let addr_key =
                    match !peer with
                    | Some (Unix.ADDR_INET (ip, port)) ->
                        Unix.string_of_inet_addr ip ^ ":"
                        ^ string_of_int port
                    | Some (Unix.ADDR_UNIX p) -> p
                    | None -> ""
                  in
                  let params = crandom in
                  if cookie <> ""
                     && cookie_verify ~secret:cookie_secret
                          ~client_addr:addr_key ~params cookie
                  then
                    client_hello :=
                      Some (body, crandom, ciphers, sigalgs, groups)
                  else begin
                    let c =
                      cookie_make ~secret:cookie_secret
                        ~client_addr:addr_key ~params
                    in
                    let hvr_body =
                      u16 version
                      ^ String.make 1 (Char.chr (String.length c))
                      ^ c
                    in
                    dbg "CH no/invalid cookie, sending HVR";
                    let seq = !epoch0_seq in
                    epoch0_seq := Int64.succ seq;
                    let rec_bytes =
                      Bytes.of_string
                        (encode_record
                           { content_type = 22; epoch = 0; seq;
                             fragment = hs_msg 3 0 hvr_body })
                    in
                    Bytes.set rec_bytes 2 '\xff';
                    send_datagram (Bytes.to_string rec_bytes)
                  end
                end)
              (complete_handshake r))
        records
    done;
    let (ch_body, client_random, ciphers, sigalgs, groups) =
      Option.get !client_hello
    in
    if groups <> [] && not (List.mem 0x0017 groups) then dtls_fail (-5);
    let kind = Tls_server.ctx_key_kind ctx in
    let cipher_candidates =
      match kind with
      | `Rsa | `Rsa_pss -> [ (0xc02f, 16); (0xc030, 32) ]
      | `Ec256 | `Ec384 | `Ed25519 -> [ (0xc02b, 16); (0xc02c, 32) ]
    in
    let (cipher, key_len) =
      match
        List.find_opt (fun (c, _) -> List.mem c ciphers) cipher_candidates
      with
      | Some x -> x
      | None -> dtls_fail (-5)
    in
    let sigalg =
      let preferred =
        match kind with
        | `Rsa -> [ 0x0401; 0x0501; 0x0601 ]
        | `Rsa_pss -> [ 0x0809; 0x080a; 0x080b ]
        | `Ec256 -> [ 0x0403 ]
        | `Ec384 -> [ 0x0503 ]
        | `Ed25519 -> [ 0x0807 ]
      in
      match preferred with
      | [] -> dtls_fail (-5)
      | first :: _ ->
          if sigalgs = [] then first
          else
            match List.find_opt (fun a -> List.mem a sigalgs) preferred with
            | Some a -> a
            | None -> dtls_fail (-5)
    in
    let server_random = rng 32 in
    let (eph_priv, eph_pub) =
      match Tls_server.ecdhe_p256_keypair ~rng with
      | Some x -> x
      | None -> dtls_fail (-5)
    in
    (* phase 2: server flight *)
    let sh_body =
      u16 version ^ server_random
      ^ "\x00" (* session id: empty *)
      ^ u16 cipher ^ "\x00" (* null compression *)
      ^ u16 11
      ^ u16 0xff01 ^ u16 1 ^ "\x00" (* renegotiation_info *)
      ^ u16 0x000b ^ u16 2 ^ "\x01\x00" (* ec_point_formats *)
    in
    let cert_body =
      let ders = Tls_server.ctx_chain_ders ctx in
      let entries =
        String.concat "" (List.map (fun d -> u24 (String.length d) ^ d) ders)
      in
      u24 (String.length entries) ^ entries
    in
    let ske_params =
      "\x03" ^ u16 0x0017
      ^ String.make 1 (Char.chr (String.length eph_pub))
      ^ eph_pub
    in
    let signature =
      match
        Tls_server.ctx_sign_tls12 ctx ~sigalg
          (client_random ^ server_random ^ ske_params) ~rng
      with
      | Some s -> s
      | None -> dtls_fail (-5)
    in
    let ske_body = ske_params ^ u16 sigalg ^ u16 (String.length signature) ^ signature in
    let transcript = ref [] in
    let add_transcript typ seq body =
      transcript := hs_msg typ seq body :: !transcript
    in
    add_transcript 1 1 ch_body;
    add_transcript 2 1 sh_body;
    add_transcript 11 2 cert_body;
    add_transcript 12 3 ske_body;
    add_transcript 14 4 "";
    let server_flight =
      String.concat ""
        (List.map
           (fun (seq, typ, body) ->
             let s = !epoch0_seq in
             epoch0_seq := Int64.succ s;
             encode_record
               { content_type = 22; epoch = 0; seq = s;
                 fragment = hs_msg typ seq body })
           [ (1, 2, sh_body); (2, 11, cert_body); (3, 12, ske_body);
             (4, 14, "") ])
    in
    dbg "CH ok cipher=%04x sigalg=%04x, sending server flight" cipher sigalg;
    send_datagram server_flight;
    (* phase 3: client flight (CKE, CCS, Finished) *)
    let cke_body = ref None in
    let ccs_seen = ref false in
    let finished_record = ref None in
    let attempts = ref 0 in
    while !finished_record = None do
      incr attempts;
      if !attempts > 60 then dtls_fail (-5);
      let records = recv_records 2.0 in
      if records = [] then send_datagram server_flight;
      List.iter
        (fun r ->
          dbg "client flight record type=%d epoch=%d seq=%Ld len=%d" r.content_type r.epoch r.seq (String.length r.fragment);
          match (r.content_type, r.epoch) with
          | 21, 0 -> dtls_fail (-5)
          | 20, 0 -> ccs_seen := true
          | 22, 0 ->
              List.iter
                (fun (typ, _seq, body) ->
                  if typ = 16 then cke_body := Some body
                  else if typ = 1 then
                    (* retransmitted ClientHello: resend our flight *)
                    send_datagram server_flight)
                (complete_handshake r)
          | 22, 1 -> finished_record := Some r
          | _ -> ())
        records
    done;
    let cke = Option.get !cke_body in
    if not !ccs_seen then dtls_fail (-5);
    if String.length cke < 1 then dtls_fail (-5);
    let point_len = get_u8 cke 0 in
    if String.length cke <> 1 + point_len then dtls_fail (-5);
    let client_pub = String.sub cke 1 point_len in
    let pre_master =
      match Tls_server.ecdhe_p256_shared ~priv:eph_priv client_pub with
      | Some s -> s
      | None -> dtls_fail (-5)
    in
    let prf_hash = if key_len = 32 then Sha384 else Sha256 in
    let master =
      master_secret prf_hash ~pre_master ~client_random ~server_random
    in
    let kb =
      key_block prf_hash ~master ~client_random ~server_random ~key_len
    in
    add_transcript 16 2 cke;
    let transcript_hash =
      hash_fn prf_hash (String.concat "" (List.rev !transcript))
    in
    let decrypt_epoch1 key iv (r : record) =
      let frag = r.fragment in
      if String.length frag < 8 + 16 then None
      else
        let explicit = String.sub frag 0 8 in
        let ct_len = String.length frag - 8 - 16 in
        let ciphertext = String.sub frag 8 ct_len in
        let tag = String.sub frag (8 + ct_len) 16 in
        Tls_server.aes_gcm_decrypt ~key ~nonce:(iv ^ explicit)
          ~aad:(aead_additional_data r ~plaintext_len:ct_len)
          ~ciphertext ~tag
    in
    let fin_plain =
      match
        decrypt_epoch1 kb.client_write_key kb.client_write_iv
          (Option.get !finished_record)
      with
      | Some p -> p
      | None -> dtls_fail (-5)
    in
    let expected_client =
      prf prf_hash ~secret:master ~label:"client finished"
        ~seed:transcript_hash 12
    in
    (match decode_handshake fin_plain with
     | Some h
       when h.msg_type = 20 && h.body = expected_client
            && String.length h.body = 12 ->
         add_transcript 20 3 h.body
     | _ -> dtls_fail (-5));
    let server_verify =
      prf prf_hash ~secret:master ~label:"server finished"
        ~seed:(hash_fn prf_hash (String.concat "" (List.rev !transcript)))
        12
    in
    let fin_msg = hs_msg 20 5 server_verify in
    let ccs_record =
      let s = !epoch0_seq in
      epoch0_seq := Int64.succ s;
      encode_record
        { content_type = 20; epoch = 0; seq = s; fragment = "\x01" }
    in
    let fin_record =
      let nonce = aead_nonce ~salt:kb.server_write_iv ~epoch:1 ~seq:0L in
      let aad =
        aead_additional_data
          { content_type = 22; epoch = 1; seq = 0L; fragment = "" }
          ~plaintext_len:(String.length fin_msg)
      in
      let (ct, tag) =
        Tls_server.aes_gcm_encrypt ~key:kb.server_write_key ~nonce ~aad
          fin_msg
      in
      encode_record
        { content_type = 22; epoch = 1; seq = 0L;
          fragment = String.sub nonce 4 8 ^ ct ^ tag }
    in
    let final_flight = ccs_record ^ fin_record in
    send_datagram final_flight;
    Ok
      { d_fd = fd; d_peer = !peer; d_key_r = kb.client_write_key;
        d_iv_r = kb.client_write_iv; d_key_w = kb.server_write_key;
        d_iv_w = kb.server_write_iv; d_seq_w = 1L;
        d_seq_r_max =
          (Option.get !finished_record).seq;
        d_plain = ""; d_dead = false; d_final_flight = final_flight;
        d_connected = !connected }
  with
  | Dtls_fail code ->
      dbg "accept fail %d" code;
      Error code
  | Unix.Unix_error (e, f, a) ->
      dbg "accept unix error %s %s %s" (Unix.error_message e) f a;
      Error (-5)
  | exn ->
      dbg "accept exn %s" (Printexc.to_string exn);
      Error (-5)

let session_send session data =
  (match session.d_peer with
   | Some addr when not session.d_connected ->
       Unix.connect session.d_fd addr;
       session.d_connected <- true
   | _ -> ());
  Unix.send session.d_fd (Bytes.of_string data) 0
    (String.length data) []

let encrypt_app session content_type plaintext =
  let seq = session.d_seq_w in
  session.d_seq_w <- Int64.succ seq;
  let nonce = aead_nonce ~salt:session.d_iv_w ~epoch:1 ~seq in
  let aad =
    aead_additional_data
      { content_type; epoch = 1; seq; fragment = "" }
      ~plaintext_len:(String.length plaintext)
  in
  let (ct, tag) =
    Tls_server.aes_gcm_encrypt ~key:session.d_key_w ~nonce ~aad plaintext
  in
  encode_record
    { content_type; epoch = 1; seq;
      fragment = String.sub nonce 4 8 ^ ct ^ tag }

let read session ~cap =
  if session.d_dead || cap <= 0 then Error (-5)
  else
    try
      let rec fill () =
        if session.d_plain <> "" then ()
        else begin
          let buf = Bytes.make 65536 '\000' in
          let (n, addr) = Unix.recvfrom session.d_fd buf 0 65536 [] in
          if n <= 0 then dtls_fail (-5);
          if session.d_peer <> Some addr then begin
            session.d_peer <- Some addr;
            session.d_connected <- false
          end;
          let data = Bytes.sub_string buf 0 n in
          let rec loop off =
            if off < n then
              match decode_record (String.sub data off (n - off)) with
              | None -> ()
              | Some (r, used) ->
                  (match (r.content_type, r.epoch) with
                   | 23, 1 ->
                       if Int64.compare r.seq session.d_seq_r_max > 0
                       then begin
                         let frag = r.fragment in
                         if String.length frag >= 8 + 16 then begin
                           let explicit = String.sub frag 0 8 in
                           let ct_len = String.length frag - 8 - 16 in
                           match
                             Tls_server.aes_gcm_decrypt
                               ~key:session.d_key_r
                               ~nonce:(session.d_iv_r ^ explicit)
                               ~aad:
                                 (aead_additional_data r
                                    ~plaintext_len:ct_len)
                               ~ciphertext:(String.sub frag 8 ct_len)
                               ~tag:
                                 (String.sub frag (8 + ct_len) 16)
                           with
                           | Some plain ->
                               session.d_seq_r_max <- r.seq;
                               session.d_plain <-
                                 session.d_plain ^ plain
                           | None -> ()
                         end
                       end
                   | 21, 1 ->
                       (* alert incl. close_notify: sci SSL_read <= 0 *)
                       session.d_dead <- true;
                       dtls_fail (-5)
                   | 22, 1 ->
                       (* retransmitted client Finished: resend ours *)
                       ignore (session_send session session.d_final_flight)
                   | _ -> ());
                  loop (off + used)
          in
          loop 0;
          fill ()
        end
      in
      fill ();
      let take = min cap (String.length session.d_plain) in
      let out = String.sub session.d_plain 0 take in
      session.d_plain <-
        String.sub session.d_plain take
          (String.length session.d_plain - take);
      Ok out
    with
    | Dtls_fail code -> Error code
    | Unix.Unix_error _ ->
        session.d_dead <- true;
        Error (-5)
    | _ ->
        session.d_dead <- true;
        Error (-5)

let write session data =
  if session.d_dead || data = "" then Error (-5)
  else
    try
      let total = String.length data in
      let rec loop off =
        if off < total then begin
          let chunk = min 8192 (total - off) in
          let record =
            encrypt_app session 23 (String.sub data off chunk)
          in
          let sent = session_send session record in
          if sent <= 0 then dtls_fail (-5);
          loop (off + chunk)
        end
      in
      loop 0;
      Ok total
    with
    | Dtls_fail code -> Error code
    | Unix.Unix_error _ ->
        session.d_dead <- true;
        Error (-5)
    | _ ->
        session.d_dead <- true;
        Error (-5)

let close session =
  if not session.d_dead then begin
    (try
       ignore
         (session_send session (encrypt_app session 21 "\x01\x00"))
     with _ -> ());
    session.d_dead <- true
  end;
  0
