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
  else if get_u16 s 1 <> version then None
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

let hmac_sha256 ~key msg =
  let key =
    if String.length key > 64 then Tls_server.sha256 key else key
  in
  let padded = key ^ String.make (64 - String.length key) '\x00' in
  let xor c =
    String.map (fun ch -> Char.chr (Char.code ch lxor c)) padded
  in
  Tls_server.sha256 (xor 0x5c ^ Tls_server.sha256 (xor 0x36 ^ msg))

let prf ~secret ~label ~seed len =
  let seed = label ^ seed in
  let rec loop a acc have =
    if have >= len then String.sub acc 0 len
    else
      let a = hmac_sha256 ~key:secret a in
      let out = hmac_sha256 ~key:secret (a ^ seed) in
      loop a (acc ^ out) (have + String.length out)
  in
  if len <= 0 then "" else loop seed "" 0

let master_secret ~pre_master ~client_random ~server_random =
  prf ~secret:pre_master ~label:"master secret"
    ~seed:(client_random ^ server_random) 48

type key_block = {
  client_write_key : string;
  server_write_key : string;
  client_write_iv : string;
  server_write_iv : string;
}

let key_block ~master ~client_random ~server_random ~key_len =
  let raw =
    prf ~secret:master ~label:"key expansion"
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
