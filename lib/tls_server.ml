(* Native TLS 1.3 server core for sa_std_tls_server_*; see
   tls_server.mli and docs/TLS_SERVER_BATCH.md.  Self-contained:
   stdlib + Unix only, no new dune dependencies, so the module drops
   into the existing [sci] library (lib/dune has no module list).
   The crypto mirrors what interp already carries for the TLS 1.3
   client (X25519, AES-GCM, HKDF, RSA/ECDSA/Ed25519 verification),
   extended with the signing side a server needs (RSA-PSS, ECDSA,
   Ed25519) and a Montgomery bignum so RSA private-key operations
   are fast enough.  Not constant-time: secret-dependent branches in
   the X25519 ladder, ECDSA nonce handling and RSA exponentiation
   follow the same posture as interp's client crypto. *)

let status_ok = 0
let status_unsupported = -1
let status_io = -5
let status_no_memory = -12
let status_invalid = -22
let status_tls_verify = -100

let supported () = true

let status_json () =
  "{\"module\":\"tls_server\",\"backend\":\"native-ocaml\",\
   \"supported\":true,\"protocolMachine\":true}"

let random_bytes n =
  let ic = open_in_bin "/dev/urandom" in
  let buf = Bytes.create n in
  (try really_input ic buf 0 n
   with e ->
     close_in_noerr ic;
     raise (Failure ("tls_server: /dev/urandom: " ^ Printexc.to_string e)));
  close_in ic;
  Bytes.to_string buf

(* ---- small helpers ---- *)

let u8 s i = Char.code s.[i]
let u16 s i = (u8 s i lsl 8) lor u8 s (i + 1)
let u24 s i = (u8 s i lsl 16) lor (u8 s (i + 1) lsl 8) lor u8 s (i + 2)

let put_u16 v =
  String.init 2 (fun i -> Char.chr ((v lsr (8 * (1 - i))) land 0xff))

let put_u24 v =
  String.init 3 (fun i -> Char.chr ((v lsr (8 * (2 - i))) land 0xff))

let vec8 s = String.make 1 (Char.chr (String.length s)) ^ s
let vec16 s = put_u16 (String.length s) ^ s
let vec24 s = put_u24 (String.length s) ^ s

let handshake_msg typ body =
  String.make 1 (Char.chr typ) ^ vec24 body

let xor_bytes a b =
  String.init (String.length a) (fun i ->
      Char.chr (u8 a i lxor u8 b i))

let hex_upper ?(colon = false) s =
  let digits = "0123456789ABCDEF" in
  let buf = Buffer.create (String.length s * 3) in
  String.iteri
    (fun i ch ->
       if colon && i > 0 then Buffer.add_char buf ':';
       let b = Char.code ch in
       Buffer.add_char buf digits.[b lsr 4];
       Buffer.add_char buf digits.[b land 15])
    s;
  Buffer.contents buf

let json_escape s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun ch ->
       match ch with
       | '"' -> Buffer.add_string buf "\\\""
       | '\\' -> Buffer.add_string buf "\\\\"
       | '\n' -> Buffer.add_string buf "\\n"
       | '\r' -> Buffer.add_string buf "\\r"
       | '\t' -> Buffer.add_string buf "\\t"
       | ch when Char.code ch < 0x20 ->
           Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code ch))
       | ch -> Buffer.add_char buf ch)
    s;
  Buffer.contents buf

let negotiated_json_of ~version ~cipher ~alpn =
  Printf.sprintf "{\"version\":\"%s\",\"cipher\":\"%s\",\"alpn\":\"%s\"}"
    (json_escape version) (json_escape cipher) (json_escape alpn)

(* ---- SHA-256 / SHA-512 family ---- *)

let rotr32 x n =
  Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))

let sha256_k =
  [| 0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
     0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
     0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
     0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
     0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
     0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
     0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
     0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
     0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
     0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
     0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
     0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
     0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l |]

let sha256 data =
  let len = String.length data in
  let pad_len =
    let rem = (len + 1) mod 64 in
    if rem <= 56 then 56 - rem else 120 - rem
  in
  let total = len + 1 + pad_len + 8 in
  let msg = Bytes.make total '\000' in
  Bytes.blit_string data 0 msg 0 len;
  Bytes.set msg len '\128';
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  for i = 0 to 7 do
    Bytes.set msg (total - 8 + i)
      (Char.chr
         (Int64.to_int
            (Int64.logand
               (Int64.shift_right_logical bitlen (8 * (7 - i)))
               0xffL)))
  done;
  let h =
    [| 0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
       0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l |]
  in
  let w = Array.make 64 0l in
  let be32 i =
    Int32.of_int
      ((Char.code (Bytes.get msg i) lsl 24)
       lor (Char.code (Bytes.get msg (i + 1)) lsl 16)
       lor (Char.code (Bytes.get msg (i + 2)) lsl 8)
       lor Char.code (Bytes.get msg (i + 3)))
  in
  let off = ref 0 in
  while !off < total do
    for t = 0 to 15 do w.(t) <- be32 (!off + (t * 4)) done;
    for t = 16 to 63 do
      let x = w.(t - 15) and y = w.(t - 2) in
      let s0 =
        Int32.logxor
          (Int32.logxor (rotr32 x 7) (rotr32 x 18))
          (Int32.shift_right_logical x 3)
      in
      let s1 =
        Int32.logxor
          (Int32.logxor (rotr32 y 17) (rotr32 y 19))
          (Int32.shift_right_logical y 10)
      in
      w.(t) <- Int32.add (Int32.add (Int32.add w.(t - 16) s0) w.(t - 7)) s1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3)
    and e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for t = 0 to 63 do
      let s1 =
        Int32.logxor
          (Int32.logxor (rotr32 !e 6) (rotr32 !e 11))
          (rotr32 !e 25)
      in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let t1 =
        Int32.add
          (Int32.add (Int32.add (Int32.add !hh s1) ch) sha256_k.(t))
          w.(t)
      in
      let s0 =
        Int32.logxor
          (Int32.logxor (rotr32 !a 2) (rotr32 !a 13))
          (rotr32 !a 22)
      in
      let maj =
        Int32.logxor
          (Int32.logxor (Int32.logand !a !b) (Int32.logand !a !c))
          (Int32.logand !b !c)
      in
      let t2 = Int32.add s0 maj in
      hh := !g; g := !f; f := !e;
      e := Int32.add !d t1;
      d := !c; c := !b; b := !a;
      a := Int32.add t1 t2
    done;
    let vals = [| !a; !b; !c; !d; !e; !f; !g; !hh |] in
    for i = 0 to 7 do h.(i) <- Int32.add h.(i) vals.(i) done;
    off := !off + 64
  done;
  String.init 32 (fun i ->
      Char.chr
        (Int32.to_int
           (Int32.logand
              (Int32.shift_right_logical h.(i / 4) (8 * (3 - (i mod 4))))
              0xffl)))

let rotr64 x n =
  Int64.logor (Int64.shift_right_logical x n) (Int64.shift_left x (64 - n))

let sha512_k =
  [| 0x428a2f98d728ae22L; 0x7137449123ef65cdL; 0xb5c0fbcfec4d3b2fL;
     0xe9b5dba58189dbbcL; 0x3956c25bf348b538L; 0x59f111f1b605d019L;
     0x923f82a4af194f9bL; 0xab1c5ed5da6d8118L; 0xd807aa98a3030242L;
     0x12835b0145706fbeL; 0x243185be4ee4b28cL; 0x550c7dc3d5ffb4e2L;
     0x72be5d74f27b896fL; 0x80deb1fe3b1696b1L; 0x9bdc06a725c71235L;
     0xc19bf174cf692694L; 0xe49b69c19ef14ad2L; 0xefbe4786384f25e3L;
     0x0fc19dc68b8cd5b5L; 0x240ca1cc77ac9c65L; 0x2de92c6f592b0275L;
     0x4a7484aa6ea6e483L; 0x5cb0a9dcbd41fbd4L; 0x76f988da831153b5L;
     0x983e5152ee66dfabL; 0xa831c66d2db43210L; 0xb00327c898fb213fL;
     0xbf597fc7beef0ee4L; 0xc6e00bf33da88fc2L; 0xd5a79147930aa725L;
     0x06ca6351e003826fL; 0x142929670a0e6e70L; 0x27b70a8546d22ffcL;
     0x2e1b21385c26c926L; 0x4d2c6dfc5ac42aedL; 0x53380d139d95b3dfL;
     0x650a73548baf63deL; 0x766a0abb3c77b2a8L; 0x81c2c92e47edaee6L;
     0x92722c851482353bL; 0xa2bfe8a14cf10364L; 0xa81a664bbc423001L;
     0xc24b8b70d0f89791L; 0xc76c51a30654be30L; 0xd192e819d6ef5218L;
     0xd69906245565a910L; 0xf40e35855771202aL; 0x106aa07032bbd1b8L;
     0x19a4c116b8d2d0c8L; 0x1e376c085141ab53L; 0x2748774cdf8eeb99L;
     0x34b0bcb5e19b48a8L; 0x391c0cb3c5c95a63L; 0x4ed8aa4ae3418acbL;
     0x5b9cca4f7763e373L; 0x682e6ff3d6b2b8a3L; 0x748f82ee5defb2fcL;
     0x78a5636f43172f60L; 0x84c87814a1f0ab72L; 0x8cc702081a6439ecL;
     0x90befffa23631e28L; 0xa4506cebde82bde9L; 0xbef9a3f7b2c67915L;
     0xc67178f2e372532bL; 0xca273eceea26619cL; 0xd186b8c721c0c207L;
     0xeada7dd6cde0eb1eL; 0xf57d4f7fee6ed178L; 0x06f067aa72176fbaL;
     0x0a637dc5a2c898a6L; 0x113f9804bef90daeL; 0x1b710b35131c471bL;
     0x28db77f523047d84L; 0x32caab7b40c72493L; 0x3c9ebe0a15c9bebcL;
     0x431d67c49c100d4cL; 0x4cc5d4becb3e42b6L; 0x597f299cfc657e2aL;
     0x5fcb6fab3ad6faecL; 0x6c44198c4a475817L |]

let sha512_gen h0 out_words data =
  let len = String.length data in
  let pad_len =
    let rem = (len + 1) mod 128 in
    if rem <= 112 then 112 - rem else 240 - rem
  in
  let total = len + 1 + pad_len + 16 in
  let msg = Bytes.make total '\000' in
  Bytes.blit_string data 0 msg 0 len;
  Bytes.set msg len '\128';
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  for i = 0 to 7 do
    Bytes.set msg (total - 8 + i)
      (Char.chr
         (Int64.to_int
            (Int64.logand
               (Int64.shift_right_logical bitlen (8 * (7 - i)))
               0xffL)))
  done;
  let h = Array.copy h0 in
  let w = Array.make 80 0L in
  let off = ref 0 in
  while !off < total do
    for t = 0 to 15 do
      let v = ref 0L in
      for j = 0 to 7 do
        v :=
          Int64.logor (Int64.shift_left !v 8)
            (Int64.of_int (Char.code (Bytes.get msg (!off + (t * 8) + j))))
      done;
      w.(t) <- !v
    done;
    for t = 16 to 79 do
      let x = w.(t - 15) and y = w.(t - 2) in
      let s0 =
        Int64.logxor
          (Int64.logxor (rotr64 x 1) (rotr64 x 8))
          (Int64.shift_right_logical x 7)
      in
      let s1 =
        Int64.logxor
          (Int64.logxor (rotr64 y 19) (rotr64 y 61))
          (Int64.shift_right_logical y 6)
      in
      w.(t) <- Int64.add (Int64.add (Int64.add w.(t - 16) s0) w.(t - 7)) s1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3)
    and e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for t = 0 to 79 do
      let s1 =
        Int64.logxor
          (Int64.logxor (rotr64 !e 14) (rotr64 !e 18))
          (rotr64 !e 41)
      in
      let ch =
        Int64.logxor (Int64.logand !e !f)
          (Int64.logand (Int64.lognot !e) !g)
      in
      let t1 =
        Int64.add
          (Int64.add (Int64.add (Int64.add !hh s1) ch) sha512_k.(t))
          w.(t)
      in
      let s0 =
        Int64.logxor
          (Int64.logxor (rotr64 !a 28) (rotr64 !a 34))
          (rotr64 !a 39)
      in
      let maj =
        Int64.logxor
          (Int64.logxor (Int64.logand !a !b) (Int64.logand !a !c))
          (Int64.logand !b !c)
      in
      let t2 = Int64.add s0 maj in
      hh := !g; g := !f; f := !e;
      e := Int64.add !d t1;
      d := !c; c := !b; b := !a;
      a := Int64.add t1 t2
    done;
    let vals = [| !a; !b; !c; !d; !e; !f; !g; !hh |] in
    for i = 0 to 7 do h.(i) <- Int64.add h.(i) vals.(i) done;
    off := !off + 128
  done;
  String.init (out_words * 8) (fun i ->
      Char.chr
        (Int64.to_int
           (Int64.logand
              (Int64.shift_right_logical h.(i / 8) (8 * (7 - (i mod 8))))
              0xffL)))

let sha512 =
  sha512_gen
    [| 0x6a09e667f3bcc908L; 0xbb67ae8584caa73bL; 0x3c6ef372fe94f82bL;
       0xa54ff53a5f1d36f1L; 0x510e527fade682d1L; 0x9b05688c2b3e6c1fL;
       0x1f83d9abfb41bd6bL; 0x5be0cd19137e2179L |]
    8

let sha384 =
  sha512_gen
    [| 0xcbbb9d5dc1059ed8L; 0x629a292a367cd507L; 0x9159015a3070dd17L;
       0x152fecd8f70e5939L; 0x67332667ffc00b31L; 0x8eb44a8768581511L;
       0xdb0c2e0d64f98fa7L; 0x47b5481dbefa4fa4L |]
    6

(* hash selector: 0 = SHA-256, 1 = SHA-384, 2 = SHA-512 *)
let hash_of_code = function
  | 0 -> sha256
  | 1 -> sha384
  | _ -> sha512

let hash_len_of_code = function 0 -> 32 | 1 -> 48 | _ -> 64
let hash_block_of_code = function 0 -> 64 | _ -> 128

let hmac code key msg =
  let digest = hash_of_code code in
  let block = hash_block_of_code code in
  let key =
    if String.length key > block then digest key else key
  in
  let kpad = Bytes.make block '\000' in
  Bytes.blit_string key 0 kpad 0 (String.length key);
  let ipad = Bytes.map (fun ch -> Char.chr (Char.code ch lxor 0x36)) kpad in
  let opad = Bytes.map (fun ch -> Char.chr (Char.code ch lxor 0x5c)) kpad in
  digest (Bytes.to_string opad ^ digest (Bytes.to_string ipad ^ msg))

let mgf1 code seed len =
  let digest = hash_of_code code in
  let buf = Buffer.create len in
  let counter = ref 0 in
  while Buffer.length buf < len do
    let c =
      String.init 4 (fun i ->
          Char.chr ((!counter lsr (8 * (3 - i))) land 0xff))
    in
    Buffer.add_string buf (digest (seed ^ c));
    incr counter
  done;
  String.sub (Buffer.contents buf) 0 len

(* ---- AES-GCM (encrypt block only; GCM uses it both ways) ---- *)

let aes_sbox =
  (* generated: GF(2^8) inverse + AES affine transform *)
  let gf_mul a b =
    let r = ref 0 and a = ref a and b = ref b in
    while !b > 0 do
      if !b land 1 = 1 then r := !r lxor !a;
      a := if !a land 0x80 <> 0 then ((!a lsl 1) lxor 0x11b) land 0xff
           else (!a lsl 1) land 0xff;
      b := !b lsr 1
    done;
    !r
  in
  Array.init 256 (fun i ->
      let inv =
        if i = 0 then 0
        else begin
          let r = ref 1 in
          for _ = 1 to 254 do r := gf_mul !r i done;
          !r
        end
      in
      let rot x n = ((x lsl n) lor (x lsr (8 - n))) land 0xff in
      inv lxor rot inv 1 lxor rot inv 2 lxor rot inv 3 lxor rot inv 4
      lxor 0x63)

let aes_xtime x =
  let x = x lsl 1 in
  if x land 0x100 <> 0 then (x lxor 0x11b) land 0xff else x land 0xff

let aes_expand_key key =
  let nk = String.length key / 4 in
  let nr = nk + 6 in
  let w = Bytes.make (16 * (nr + 1)) '\000' in
  Bytes.blit_string key 0 w 0 (String.length key);
  let rcon = ref 1 in
  for i = nk to (4 * (nr + 1)) - 1 do
    let t = Array.init 4 (fun j -> Char.code (Bytes.get w ((4 * (i - 1)) + j))) in
    if i mod nk = 0 then begin
      let t0 = t.(0) in
      t.(0) <- aes_sbox.(t.(1)) lxor !rcon;
      t.(1) <- aes_sbox.(t.(2));
      t.(2) <- aes_sbox.(t.(3));
      t.(3) <- aes_sbox.(t0);
      rcon := aes_xtime !rcon
    end else if nk > 6 && i mod nk = 4 then begin
      for j = 0 to 3 do t.(j) <- aes_sbox.(t.(j)) done
    end;
    for j = 0 to 3 do
      Bytes.set w ((4 * i) + j)
        (Char.chr
           (Char.code (Bytes.get w ((4 * (i - nk)) + j)) lxor t.(j)))
    done
  done;
  w

let aes_encrypt_block expanded block =
  let nr = (Bytes.length expanded / 16) - 1 in
  let s = Array.init 16 (fun i -> Char.code block.[i]) in
  let add_rk round =
    for i = 0 to 15 do
      s.(i) <- s.(i) lxor Char.code (Bytes.get expanded ((16 * round) + i))
    done
  in
  add_rk 0;
  for round = 1 to nr do
    for i = 0 to 15 do s.(i) <- aes_sbox.(s.(i)) done;
    (* ShiftRows: state is column-major, index = col*4+row *)
    let t = Array.copy s in
    for row = 0 to 3 do
      for col = 0 to 3 do
        s.((col * 4) + row) <- t.((((col + row) mod 4) * 4) + row)
      done
    done;
    if round < nr then begin
      for col = 0 to 3 do
        let a0 = s.(col * 4) and a1 = s.((col * 4) + 1)
        and a2 = s.((col * 4) + 2) and a3 = s.((col * 4) + 3) in
        let x0 = aes_xtime a0 and x1 = aes_xtime a1
        and x2 = aes_xtime a2 and x3 = aes_xtime a3 in
        s.(col * 4) <- x0 lxor (x1 lxor a1) lxor a2 lxor a3;
        s.((col * 4) + 1) <- a0 lxor x1 lxor (x2 lxor a2) lxor a3;
        s.((col * 4) + 2) <- a0 lxor a1 lxor x2 lxor (x3 lxor a3);
        s.((col * 4) + 3) <- (x0 lxor a0) lxor a1 lxor a2 lxor x3
      done
    end;
    add_rk round
  done;
  String.init 16 (fun i -> Char.chr s.(i))

let ghash_mul x h =
  let get64 s off =
    let r = ref 0L in
    for i = 0 to 7 do
      r := Int64.logor (Int64.shift_left !r 8)
             (Int64.of_int (Char.code s.[off + i]))
    done;
    !r
  in
  let xhi = ref (get64 x 0) and xlo = ref (get64 x 8) in
  let vhi = ref (get64 h 0) and vlo = ref (get64 h 8) in
  let zhi = ref 0L and zlo = ref 0L in
  for _ = 1 to 128 do
    if Int64.shift_right_logical !xhi 63 <> 0L then begin
      zhi := Int64.logxor !zhi !vhi;
      zlo := Int64.logxor !zlo !vlo
    end;
    xhi := Int64.logor (Int64.shift_left !xhi 1)
             (Int64.shift_right_logical !xlo 63);
    xlo := Int64.shift_left !xlo 1;
    let lsb = Int64.logand !vlo 1L in
    vlo := Int64.logor (Int64.shift_right_logical !vlo 1)
             (Int64.shift_left !vhi 63);
    vhi := Int64.shift_right_logical !vhi 1;
    if lsb <> 0L then
      vhi := Int64.logxor !vhi 0xe100000000000000L
  done;
  let out = Bytes.make 16 '\000' in
  let put64 off v =
    for i = 0 to 7 do
      Bytes.set out (off + i)
        (Char.chr
           (Int64.to_int
              (Int64.logand (Int64.shift_right_logical v (8 * (7 - i))) 0xffL)))
    done
  in
  put64 0 !zhi;
  put64 8 !zlo;
  Bytes.to_string out

let ghash h aad ct =
  let y = ref (String.make 16 '\000') in
  let feed data =
    let len = String.length data in
    for b = 0 to ((len + 15) / 16) - 1 do
      let blk = Bytes.make 16 '\000' in
      let n = min 16 (len - (16 * b)) in
      Bytes.blit_string data (16 * b) blk 0 n;
      y :=
        ghash_mul
          (String.init 16 (fun i ->
               Char.chr (Char.code !y.[i] lxor Char.code (Bytes.get blk i))))
          h
    done
  in
  feed aad;
  feed ct;
  let lens = Bytes.make 16 '\000' in
  let put64 off v =
    for i = 0 to 7 do
      Bytes.set lens (off + i)
        (Char.chr ((v lsr (8 * (7 - i))) land 0xff))
    done
  in
  put64 0 (String.length aad * 8);
  put64 8 (String.length ct * 8);
  ghash_mul
    (String.init 16 (fun i ->
         Char.chr (Char.code !y.[i] lxor Char.code (Bytes.get lens i))))
    h

let aes_gcm_crypt key nonce aad data encrypt =
  let expanded = aes_expand_key key in
  let h = aes_encrypt_block expanded (String.make 16 '\000') in
  let j0 = nonce ^ "\000\000\000\001" in
  let out = Bytes.make (String.length data) '\000' in
  let blocks = (String.length data + 15) / 16 in
  for b = 0 to blocks - 1 do
    let ctr = Bytes.of_string j0 in
    let counter = b + 2 in
    for i = 0 to 3 do
      Bytes.set ctr (15 - i) (Char.chr ((counter lsr (8 * i)) land 0xff))
    done;
    let ks = aes_encrypt_block expanded (Bytes.to_string ctr) in
    let n = min 16 (String.length data - (16 * b)) in
    for i = 0 to n - 1 do
      Bytes.set out ((16 * b) + i)
        (Char.chr (Char.code data.[(16 * b) + i] lxor Char.code ks.[i]))
    done
  done;
  let ct = if encrypt then Bytes.to_string out else data in
  let s = ghash h aad ct in
  let ej0 = aes_encrypt_block expanded j0 in
  (Bytes.to_string out, xor_bytes s ej0)

(* AES-CTR (128-bit big-endian counter) for OpenSSH aes256-ctr
   private-key decryption; encrypt and decrypt are the same. *)
let aes_ctr_crypt ~key ~iv data =
  let expanded = aes_expand_key key in
  let out = Bytes.make (String.length data) '\000' in
  let ctr = Bytes.of_string iv in
  let blocks = (String.length data + 15) / 16 in
  for b = 0 to blocks - 1 do
    let ks = aes_encrypt_block expanded (Bytes.to_string ctr) in
    let n = min 16 (String.length data - (16 * b)) in
    for i = 0 to n - 1 do
      Bytes.set out ((16 * b) + i)
        (Char.chr (Char.code data.[(16 * b) + i] lxor Char.code ks.[i]))
    done;
    let rec inc i =
      if i >= 0 then begin
        let v = (Char.code (Bytes.get ctr i) + 1) land 0xff in
        Bytes.set ctr i (Char.chr v);
        if v = 0 then inc (i - 1)
      end
    in
    inc 15
  done;
  Bytes.to_string out

let aes_gcm_encrypt ~key ~nonce ~aad data =
  aes_gcm_crypt key nonce aad data true

let aes_gcm_decrypt ~key ~nonce ~aad ~ciphertext ~tag =
  let plain, want = aes_gcm_crypt key nonce aad ciphertext false in
  if want = tag then Some plain else None

(* ---- bignum: base 2^30 limbs, Montgomery multiplication ----
   Fixed limb length per modulus; values are always reduced (< n)
   except where a function says otherwise. *)

type bn = int array

let limb_mask = 0x3fffffff

let bn_of_bytes_be (bytes : string) (l : int) : bn =
  let limbs = Array.make l 0 in
  let n = String.length bytes in
  for i = 0 to n - 1 do
    let byte = Char.code bytes.[n - 1 - i] in
    let bit = i * 8 in
    let limb = bit / 30 in
    let off = bit mod 30 in
    if limb < l then begin
      limbs.(limb) <- limbs.(limb) lor ((byte lsl off) land limb_mask);
      if off > 22 && limb + 1 < l then
        limbs.(limb + 1) <- limbs.(limb + 1) lor (byte lsr (30 - off))
    end
  done;
  limbs

let bn_to_bytes_be (limbs : bn) (k : int) : string =
  String.init k (fun idx ->
      let i = k - 1 - idx in
      let bit = i * 8 in
      let limb = bit / 30 in
      let off = bit mod 30 in
      let lo = if limb < Array.length limbs then limbs.(limb) lsr off else 0 in
      let hi =
        if off > 0 && limb + 1 < Array.length limbs then
          limbs.(limb + 1) lsl (30 - off)
        else 0
      in
      Char.chr ((lo lor hi) land 0xff))

let bn_of_bytes_le (bytes : string) (l : int) : bn =
  let n = String.length bytes in
  bn_of_bytes_be (String.init n (fun i -> bytes.[n - 1 - i])) l

let bn_to_bytes_le (limbs : bn) (k : int) : string =
  let be = bn_to_bytes_be limbs k in
  String.init k (fun i -> be.[k - 1 - i])

let bn_cmp (a : bn) (b : bn) : int =
  let la = Array.length a and lb = Array.length b in
  let rec go i =
    if i < 0 then 0
    else
      let av = if i < la then a.(i) else 0 in
      let bv = if i < lb then b.(i) else 0 in
      if av <> bv then compare av bv else go (i - 1)
  in
  go (max la lb - 1)

let bn_is_zero a = Array.for_all (fun x -> x = 0) a

let bn_of_int v l =
  let a = Array.make l 0 in
  a.(0) <- v land limb_mask;
  if l > 1 then a.(1) <- (v lsr 30) land limb_mask;
  a

let bn_bit a i =
  let limb = i / 30 in
  if limb >= Array.length a then 0 else (a.(limb) lsr (i mod 30)) land 1

let bn_bitlen a =
  let rec go i =
    if i < 0 then 0
    else if a.(i) <> 0 then begin
      let v = ref a.(i) and bits = ref 0 in
      while !v > 0 do
        incr bits;
        v := !v lsr 1
      done;
      (i * 30) + !bits
    end else go (i - 1)
  in
  go (Array.length a - 1)

(* a - b in place; requires a >= b, same length *)
let bn_sub_inplace a b =
  let borrow = ref 0 in
  for i = 0 to Array.length a - 1 do
    let bv = if i < Array.length b then b.(i) else 0 in
    let v = a.(i) - bv - !borrow in
    if v < 0 then begin
      a.(i) <- v + (limb_mask + 1);
      borrow := 1
    end else begin
      a.(i) <- v;
      borrow := 0
    end
  done

(* (a + b) mod n, a,b < n *)
let bn_addmod a b n =
  let l = Array.length n in
  let out = Array.make (l + 1) 0 in
  let carry = ref 0 in
  for i = 0 to l - 1 do
    let v = a.(i) + b.(i) + !carry in
    out.(i) <- v land limb_mask;
    carry := v lsr 30
  done;
  out.(l) <- !carry;
  if bn_cmp out n >= 0 then bn_sub_inplace out n;
  Array.sub out 0 l

(* (a - b) mod n, a,b < n *)
let bn_submod a b n =
  if bn_cmp a b >= 0 then begin
    let t = Array.copy a in
    bn_sub_inplace t b;
    t
  end else begin
    let l = Array.length n in
    let raw = Array.make l 0 in
    let carry = ref 0 in
    for i = 0 to l - 1 do
      let v = a.(i) + n.(i) + !carry in
      raw.(i) <- v land limb_mask;
      carry := v lsr 30
    done;
    bn_sub_inplace raw b;
    raw
  end

type mont = {
  mn : bn;
  ml : int;
  mnprime : int; (* -n^{-1} mod 2^30 *)
  mr2 : bn; (* R^2 mod n, R = 2^(30*l) *)
}

let mont_create (n : bn) : mont =
  (* trim to the modulus length *)
  let l = ref (Array.length n) in
  while !l > 1 && n.(!l - 1) = 0 do decr l done;
  let n = Array.sub n 0 !l in
  let l = !l in
  (* Newton iteration for the inverse of n0 modulo 2^30 *)
  let inv = ref 1L in
  let n0 = Int64.of_int n.(0) in
  for _ = 1 to 5 do
    inv :=
      Int64.logand
        (Int64.mul !inv (Int64.sub 2L (Int64.mul n0 !inv)))
        0x3fffffffL
  done;
  let nprime =
    Int64.to_int (Int64.logand (Int64.neg !inv) 0x3fffffffL)
  in
  (* R^2 mod n by repeated doubling *)
  let r2 = ref (bn_of_int 1 l) in
  for _ = 1 to 60 * l do
    r2 := bn_addmod !r2 !r2 n
  done;
  { mn = n; ml = l; mnprime = nprime; mr2 = !r2 }

let mont_of_bytes_be bytes =
  let l = (String.length bytes * 8 + 29) / 30 in
  mont_create (bn_of_bytes_be bytes (max l 1))

(* Montgomery product a*b*R^{-1} mod n, a,b < n (CIOS). *)
let mont_mul (m : mont) (a : bn) (b : bn) : bn =
  let l = m.ml in
  let t = Array.make (l + 2) 0 in
  for i = 0 to l - 1 do
    let bi = Int64.of_int b.(i) in
    let carry = ref 0L in
    for j = 0 to l - 1 do
      let cur =
        Int64.add
          (Int64.add (Int64.of_int t.(j))
             (Int64.mul (Int64.of_int a.(j)) bi))
          !carry
      in
      t.(j) <- Int64.to_int (Int64.logand cur 0x3fffffffL);
      carry := Int64.shift_right_logical cur 30
    done;
    let cur = Int64.add (Int64.of_int t.(l)) !carry in
    t.(l) <- Int64.to_int (Int64.logand cur 0x3fffffffL);
    t.(l + 1) <- t.(l + 1) + Int64.to_int (Int64.shift_right_logical cur 30);
    (* reduction step *)
    let mm =
      Int64.to_int
        (Int64.logand
           (Int64.mul (Int64.of_int t.(0)) (Int64.of_int m.mnprime))
           0x3fffffffL)
    in
    let mm64 = Int64.of_int mm in
    let cur =
      Int64.add (Int64.of_int t.(0))
        (Int64.mul mm64 (Int64.of_int m.mn.(0)))
    in
    let carry = ref (Int64.shift_right_logical cur 30) in
    for j = 1 to l - 1 do
      let cur =
        Int64.add
          (Int64.add (Int64.of_int t.(j))
             (Int64.mul mm64 (Int64.of_int m.mn.(j))))
          !carry
      in
      t.(j - 1) <- Int64.to_int (Int64.logand cur 0x3fffffffL);
      carry := Int64.shift_right_logical cur 30
    done;
    let cur = Int64.add (Int64.of_int t.(l)) !carry in
    t.(l - 1) <- Int64.to_int (Int64.logand cur 0x3fffffffL);
    t.(l) <- t.(l + 1) + Int64.to_int (Int64.shift_right_logical cur 30);
    t.(l + 1) <- 0
  done;
  let out = Array.sub t 0 (l + 1) in
  if bn_cmp out m.mn >= 0 then bn_sub_inplace out m.mn;
  Array.sub out 0 l

let mont_to (m : mont) (a : bn) : bn = mont_mul m a m.mr2
let mont_from (m : mont) (a : bn) : bn = mont_mul m a (bn_of_int 1 m.ml)

(* plain (a*b) mod n via Montgomery *)
let bn_mulmod (m : mont) (a : bn) (b : bn) : bn =
  mont_from m (mont_mul m (mont_to m a) (mont_to m b))

(* base^exp mod n; exp big-endian bytes, base < n *)
let bn_modexp (m : mont) (base : bn) (exp : string) : bn =
  let result = ref (mont_to m (bn_of_int 1 m.ml)) in
  let b = mont_to m base in
  let started = ref false in
  for i = 0 to String.length exp - 1 do
    let byte = Char.code exp.[i] in
    for bit = 7 downto 0 do
      if !started then result := mont_mul m !result !result;
      if byte lsr bit land 1 = 1 then begin
        started := true;
        result := mont_mul m !result b
      end
    done
  done;
  mont_from m !result

(* a^{-1} mod prime p via Fermat *)
let bn_inv_prime (m : mont) (a : bn) : bn =
  let p_minus_2 = Array.copy m.mn in
  bn_sub_inplace p_minus_2 (bn_of_int 2 m.ml);
  let k = (bn_bitlen m.mn + 7) / 8 in
  bn_modexp m a (bn_to_bytes_be p_minus_2 k)

(* plain a*b (no reduction), for RSA CRT recombination *)
let bn_mul_plain (a : bn) (b : bn) : bn =
  let la = Array.length a and lb = Array.length b in
  let out = Array.make (la + lb) 0 in
  for i = 0 to la - 1 do
    if a.(i) <> 0 then begin
      let carry = ref 0L in
      for j = 0 to lb - 1 do
        let cur =
          Int64.add
            (Int64.add (Int64.of_int out.(i + j))
               (Int64.mul (Int64.of_int a.(i)) (Int64.of_int b.(j))))
            !carry
        in
        out.(i + j) <- Int64.to_int (Int64.logand cur 0x3fffffffL);
        carry := Int64.shift_right_logical cur 30
      done;
      out.(i + lb) <-
        out.(i + lb) + Int64.to_int !carry
    end
  done;
  out

let bn_add_plain (a : bn) (b : bn) : bn =
  let l = max (Array.length a) (Array.length b) + 1 in
  let out = Array.make l 0 in
  let carry = ref 0 in
  for i = 0 to l - 1 do
    let av = if i < Array.length a then a.(i) else 0 in
    let bv = if i < Array.length b then b.(i) else 0 in
    let v = av + bv + !carry in
    out.(i) <- v land limb_mask;
    carry := v lsr 30
  done;
  out

(* reduce a (any length) modulo m (plain arrays), bitwise *)
let bn_reduce (a : bn) (m : bn) : bn =
  let l = Array.length m in
  let rem = Array.make (l + 1) 0 in
  let m_ext = Array.make (l + 1) 0 in
  Array.blit m 0 m_ext 0 l;
  for bit = bn_bitlen a - 1 downto 0 do
    let carry = ref 0 in
    for i = 0 to l do
      let v = (rem.(i) lsl 1) lor !carry in
      rem.(i) <- v land limb_mask;
      carry := v lsr 30
    done;
    if bn_bit a bit = 1 then rem.(0) <- rem.(0) lor 1;
    if bn_cmp rem m_ext >= 0 then bn_sub_inplace rem m_ext
  done;
  Array.sub rem 0 l

let bytes_of_hex hex =
  let n = String.length hex / 2 in
  let digit c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> invalid_arg "bytes_of_hex"
  in
  String.init n (fun i -> Char.chr ((digit hex.[2 * i] lsl 4) lor digit hex.[2 * i + 1]))

(* field arithmetic in Montgomery form over a prime modulus *)
let f_add m a b = bn_addmod a b m.mn
let f_sub m a b = bn_submod a b m.mn
let f_mul m a b = mont_mul m a b
let f_sqr m a = mont_mul m a a
let f_one m = mont_to m (bn_of_int 1 m.ml)
let f_zero m = Array.make m.ml 0
let f_of_int m v = mont_to m (bn_of_int v m.ml)
let f_of_bytes_be m bytes = mont_to m (bn_of_bytes_be bytes m.ml)

let f_inv m a = mont_to m (bn_inv_prime m (mont_from m a))

let f_pow m a exp_bytes =
  mont_to m (bn_modexp m (mont_from m a) exp_bytes)

let p25519_bytes = bytes_of_hex
    "7fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffed"

let p25519_mont = lazy (mont_of_bytes_be p25519_bytes)

(* ---- X25519 (RFC 7748) ---- *)

let x25519 ~scalar ~u =
  let m = Lazy.force p25519_mont in
  let kb = Bytes.of_string scalar in
  Bytes.set kb 0 (Char.chr (Char.code (Bytes.get kb 0) land 248));
  Bytes.set kb 31 (Char.chr ((Char.code (Bytes.get kb 31) land 127) lor 64));
  let k = Bytes.to_string kb in
  let ub = Bytes.of_string u in
  Bytes.set ub 31 (Char.chr (Char.code (Bytes.get ub 31) land 127));
  let u_plain = bn_of_bytes_le (Bytes.to_string ub) m.ml in
  let u_plain =
    if bn_cmp u_plain m.mn >= 0 then bn_submod u_plain m.mn m.mn
    else u_plain
  in
  let x1 = mont_to m u_plain in
  let a24 = f_of_int m 121665 in
  let x2 = ref (f_one m) and z2 = ref (f_zero m) in
  let x3 = ref x1 and z3 = ref (f_one m) in
  let swap = ref 0 in
  let cswap s a b = if s = 1 then (b, a) else (a, b) in
  for t = 254 downto 0 do
    let kt = (Char.code k.[t / 8] lsr (t mod 8)) land 1 in
    swap := !swap lxor kt;
    let a, b = cswap !swap !x2 !x3 in
    x2 := a; x3 := b;
    let a, b = cswap !swap !z2 !z3 in
    z2 := a; z3 := b;
    swap := kt;
    let a_ = f_add m !x2 !z2 in
    let aa = f_sqr m a_ in
    let b_ = f_sub m !x2 !z2 in
    let bb = f_sqr m b_ in
    let e = f_sub m aa bb in
    let c_ = f_add m !x3 !z3 in
    let d_ = f_sub m !x3 !z3 in
    let da = f_mul m d_ a_ in
    let cb = f_mul m c_ b_ in
    let da_cb = f_add m da cb in
    x3 := f_sqr m da_cb;
    let da_m_cb = f_sub m da cb in
    z3 := f_mul m x1 (f_sqr m da_m_cb);
    x2 := f_mul m aa bb;
    z2 := f_mul m e (f_add m aa (f_mul m a24 e))
  done;
  let a, _ = cswap !swap !x2 !x3 in
  x2 := a;
  let a, _ = cswap !swap !z2 !z3 in
  z2 := a;
  let result = f_mul m !x2 (f_inv m !z2) in
  bn_to_bytes_le (mont_from m result) 32

(* ---- elliptic curves P-256 / P-384 (Jacobian, a = -3) ---- *)

type curve = {
  cname : string;
  cp : mont;
  cb : bn; (* Montgomery form *)
  cgx : bn;
  cgy : bn;
  cn : mont; (* group order *)
  cbytes : int;
}

let make_curve cname p_hex b_hex gx_hex gy_hex n_hex cbytes =
  let cp = mont_of_bytes_be (bytes_of_hex p_hex) in
  { cname;
    cp;
    cb = f_of_bytes_be cp (bytes_of_hex b_hex);
    cgx = f_of_bytes_be cp (bytes_of_hex gx_hex);
    cgy = f_of_bytes_be cp (bytes_of_hex gy_hex);
    cn = mont_of_bytes_be (bytes_of_hex n_hex);
    cbytes }

let curve_p256 =
  lazy
    (make_curve "P-256"
       "ffffffff00000001000000000000000000000000ffffffffffffffffffffffff"
       "5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b"
       "6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296"
       "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5"
       "ffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551"
       32)

let curve_p384 =
  lazy
    (make_curve "P-384"
       "fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000ffffffff"
       "b3312fa7e23ee7e4988e056be3f82d19181d9c6efe8141120314088f5013875ac656398d8a2ed19d2a85c8edd3ec2aef"
       "aa87ca22be8b05378eb1c71ef320ad746e1d3b628ba79b9859f741e082542a385502f25dbf55296c3a545e3872760ab7"
       "3617de4a96262c6f5d9e98bf9292dc29f8f41dbd289a147ce9da3113b5f0b8c00a60b1ce1d7e819d7a431d7c90ea0e5f"
       "ffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973"
       48)

type ec_point = bn * bn * bn (* Jacobian, Montgomery form *)

let ec_infinity c : ec_point = (f_one c.cp, f_one c.cp, f_zero c.cp)
let ec_is_infinity (_, _, z) = bn_is_zero z

let ec_double c ((x, y, z) : ec_point) : ec_point =
  if ec_is_infinity (x, y, z) || bn_is_zero y then ec_infinity c
  else begin
    let m = c.cp in
    let delta = f_sqr m z in
    let gamma = f_sqr m y in
    let beta = f_mul m x gamma in
    let alpha =
      let t = f_mul m (f_sub m x delta) (f_add m x delta) in
      f_add m (f_add m t t) t
    in
    let beta4 = f_add m (f_add m beta beta) (f_add m beta beta) in
    let beta8 = f_add m beta4 beta4 in
    let x' = f_sub m (f_sqr m alpha) beta8 in
    let z' =
      f_sub m (f_sub m (f_sqr m (f_add m y z)) gamma) delta
    in
    let gamma2 = f_sqr m gamma in
    let gamma2_8 =
      let g2 = f_add m gamma2 gamma2 in
      let g4 = f_add m g2 g2 in
      f_add m g4 g4
    in
    let y' = f_sub m (f_mul m alpha (f_sub m beta4 x')) gamma2_8 in
    (x', y', z')
  end

let ec_add c ((x1, y1, z1) : ec_point) ((x2, y2, z2) : ec_point) : ec_point =
  if ec_is_infinity (x1, y1, z1) then (x2, y2, z2)
  else if ec_is_infinity (x2, y2, z2) then (x1, y1, z1)
  else begin
    let m = c.cp in
    let z1z1 = f_sqr m z1 in
    let z2z2 = f_sqr m z2 in
    let u1 = f_mul m x1 z2z2 in
    let u2 = f_mul m x2 z1z1 in
    let s1 = f_mul m y1 (f_mul m z2 z2z2) in
    let s2 = f_mul m y2 (f_mul m z1 z1z1) in
    if bn_cmp u1 u2 = 0 then
      if bn_cmp s1 s2 <> 0 then ec_infinity c
      else ec_double c (x1, y1, z1)
    else begin
      let h = f_sub m u2 u1 in
      let h2 = f_add m h h in
      let i = f_sqr m h2 in
      let j = f_mul m h i in
      let r = f_add m (f_sub m s2 s1) (f_sub m s2 s1) in
      let v = f_mul m u1 i in
      let x3 = f_sub m (f_sub m (f_sqr m r) j) (f_add m v v) in
      let y3 =
        f_sub m (f_mul m r (f_sub m v x3))
          (f_add m (f_mul m s1 j) (f_mul m s1 j))
      in
      let z3 =
        f_mul m
          (f_sub m (f_sub m (f_sqr m (f_add m z1 z2)) z1z1) z2z2)
          h
      in
      (x3, y3, z3)
    end
  end

let ec_mul c (scalar : bn) (pt : ec_point) : ec_point =
  let result = ref (ec_infinity c) in
  for i = bn_bitlen scalar - 1 downto 0 do
    result := ec_double c !result;
    if bn_bit scalar i = 1 then result := ec_add c !result pt
  done;
  !result

let ec_to_affine c ((x, y, z) : ec_point) : (bn * bn) option =
  if ec_is_infinity (x, y, z) then None
  else begin
    let m = c.cp in
    let zinv = f_inv m z in
    let zinv2 = f_sqr m zinv in
    let ax = mont_from m (f_mul m x zinv2) in
    let ay = mont_from m (f_mul m y (f_mul m zinv2 zinv)) in
    Some (ax, ay)
  end

let ec_generator c : ec_point = (c.cgx, c.cgy, f_one c.cp)

let ec_pub_of_priv c d_bytes =
  let d = bn_of_bytes_be d_bytes c.cn.ml in
  match ec_to_affine c (ec_mul c d (ec_generator c)) with
  | None -> None
  | Some (x, y) ->
      Some
        ("\x04" ^ bn_to_bytes_be x c.cbytes ^ bn_to_bytes_be y c.cbytes)

let ec_parse_pub c point =
  if String.length point <> (2 * c.cbytes) + 1 || point.[0] <> '\x04' then
    None
  else begin
    let x_bytes = String.sub point 1 c.cbytes in
    let y_bytes = String.sub point (1 + c.cbytes) c.cbytes in
    let x_plain = bn_of_bytes_be x_bytes c.cp.ml in
    let y_plain = bn_of_bytes_be y_bytes c.cp.ml in
    if bn_cmp x_plain c.cp.mn >= 0 || bn_cmp y_plain c.cp.mn >= 0 then None
    else begin
      let m = c.cp in
      let x = mont_to m x_plain and y = mont_to m y_plain in
      let lhs = f_sqr m y in
      let rhs =
        f_add m
          (f_sub m (f_mul m (f_sqr m x) x)
             (f_add m (f_add m x x) x))
          c.cb
      in
      if bn_cmp lhs rhs <> 0 then None
      else Some (x, y, f_one m)
    end
  end

let ec_z_of_hash c hash =
  (* leftmost bitlen(n) bits of the hash *)
  let nbits = bn_bitlen c.cn.mn in
  let hbits = String.length hash * 8 in
  if hbits <= nbits then bn_of_bytes_be hash c.cn.ml
  else begin
    let nbytes = (nbits + 7) / 8 in
    let v = bn_of_bytes_be (String.sub hash 0 nbytes) c.cn.ml in
    let excess = (nbytes * 8) - nbits in
    if excess = 0 then v
    else begin
      (* shift right by excess (< 8) *)
      let out = Array.make c.cn.ml 0 in
      for i = 0 to c.cn.ml - 1 do
        let lo = v.(i) lsr excess in
        let hi =
          if i + 1 < c.cn.ml then
            (v.(i + 1) lsl (30 - excess)) land limb_mask
          else 0
        in
        out.(i) <- lo lor hi
      done;
      out
    end
  end

let der_encode_int bytes =
  let rec strip i =
    if i < String.length bytes - 1 && bytes.[i] = '\000' then strip (i + 1)
    else i
  in
  let body = String.sub bytes (strip 0) (String.length bytes - strip 0) in
  let body =
    if body <> "" && Char.code body.[0] >= 0x80 then "\000" ^ body else body
  in
  "\x02" ^ String.make 1 (Char.chr (String.length body)) ^ body

let ecdsa_sign c d_bytes hash_code msg rng =
  let hash = (hash_of_code hash_code) msg in
  let z = ec_z_of_hash c hash in
  let d = bn_of_bytes_be d_bytes c.cn.ml in
  let rec attempt tries =
    if tries <= 0 then None
    else begin
      let k_bytes = rng c.cbytes in
      let k = bn_of_bytes_be k_bytes c.cn.ml in
      if bn_is_zero k || bn_cmp k c.cn.mn >= 0 then attempt (tries - 1)
      else
        match ec_to_affine c (ec_mul c k (ec_generator c)) with
        | None -> attempt (tries - 1)
        | Some (x, _) ->
            let r = bn_reduce x c.cn.mn in
            if bn_is_zero r then attempt (tries - 1)
            else begin
              let kinv = bn_inv_prime c.cn k in
              let s =
                bn_mulmod c.cn kinv
                  (bn_addmod z (bn_mulmod c.cn r d) c.cn.mn)
              in
              if bn_is_zero s then attempt (tries - 1)
              else begin
                let half = Array.copy c.cn.mn in
                (* s > n/2  <=>  2s > n *)
                let s2 = bn_add_plain s s in
                let s =
                  if bn_cmp s2 half > 0 then bn_submod c.cn.mn s c.cn.mn
                  else s
                in
                let body =
                  der_encode_int (bn_to_bytes_be r c.cbytes)
                  ^ der_encode_int (bn_to_bytes_be s c.cbytes)
                in
                Some ("\x30" ^ String.make 1 (Char.chr (String.length body)) ^ body)
              end
            end
    end
  in
  attempt 100

(* DER parse is defined below; ecdsa_verify is after it. *)

(* ---- Ed25519 (RFC 8032), extended coordinates ---- *)

let ed_l_mont =
  lazy
    (mont_of_bytes_be
       (bytes_of_hex
          "1000000000000000000000000000000014def9dea2f79cd65812631a5cf5d3ed"))

let ed_d =
  lazy
    (let m = Lazy.force p25519_mont in
     f_of_bytes_be m
       (bytes_of_hex
          "52036cee2b6ffe738cc740797779e89800700a4d4141d8ab75eb4dca135978a3"))

let ed_i =
  lazy
    (let m = Lazy.force p25519_mont in
     f_of_bytes_be m
       (bytes_of_hex
          "2b8324804fc1df0b2b4d00993dfbd7a72f431806ad2fe478c4ee1b274a0ea0b0"))

type ed_point = bn * bn * bn * bn (* x, y, z, t in Montgomery form *)

let ed_base () : ed_point =
  let m = Lazy.force p25519_mont in
  let x =
    f_of_bytes_be m
      (bytes_of_hex
         "216936d3cd6e53fec0a4e231fdd6dc5c692cc7609525a7b2c9562d608f25d51a")
  in
  let y =
    f_of_bytes_be m
      (bytes_of_hex
         "6666666666666666666666666666666666666666666666666666666666666658")
  in
  (x, y, f_one m, f_mul m x y)

let ed_add ((x1, y1, z1, t1) : ed_point) ((x2, y2, z2, t2) : ed_point) :
    ed_point =
  let m = Lazy.force p25519_mont in
  let d = Lazy.force ed_d in
  let a_ = f_mul m (f_sub m y1 x1) (f_sub m y2 x2) in
  let b_ = f_mul m (f_add m y1 x1) (f_add m y2 x2) in
  let c_ =
    let dt = f_mul m d (f_mul m t1 t2) in
    f_add m dt dt
  in
  let d_ =
    let zz = f_mul m z1 z2 in
    f_add m zz zz
  in
  let e = f_sub m b_ a_ in
  let f = f_sub m d_ c_ in
  let g = f_add m d_ c_ in
  let h = f_add m b_ a_ in
  (f_mul m e f, f_mul m g h, f_mul m f g, f_mul m e h)

let ed_mul (scalar : bn) (pt : ed_point) : ed_point =
  let m = Lazy.force p25519_mont in
  let result =
    ref (f_zero m, f_one m, f_one m, f_zero m)
  in
  for i = 255 downto 0 do
    result := ed_add !result !result;
    if bn_bit scalar i = 1 then result := ed_add !result pt
  done;
  !result

let ed_encode ((x, y, z, _) : ed_point) : string =
  let m = Lazy.force p25519_mont in
  let zinv = f_inv m z in
  let xa = mont_from m (f_mul m x zinv) in
  let ya = mont_from m (f_mul m y zinv) in
  let b = Bytes.of_string (bn_to_bytes_le ya 32) in
  if xa.(0) land 1 = 1 then
    Bytes.set b 31 (Char.chr (Char.code (Bytes.get b 31) lor 0x80));
  Bytes.to_string b

let ed_decode (bytes : string) : ed_point option =
  if String.length bytes <> 32 then None
  else begin
    let m = Lazy.force p25519_mont in
    let sign = Char.code bytes.[31] lsr 7 in
    let yb = Bytes.of_string bytes in
    Bytes.set yb 31 (Char.chr (Char.code (Bytes.get yb 31) land 0x7f));
    let y_plain = bn_of_bytes_le (Bytes.to_string yb) m.ml in
    if bn_cmp y_plain m.mn >= 0 then None
    else begin
      let y = mont_to m y_plain in
      let d = Lazy.force ed_d in
      let y2 = f_sqr m y in
      let u = f_sub m y2 (f_one m) in
      let v = f_add m (f_mul m d y2) (f_one m) in
      let xx = f_mul m u (f_inv m v) in
      (* x = xx^((p+3)/8) *)
      let exp =
        bytes_of_hex
          "0ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffe"
      in
      let x0 = f_pow m xx exp in
      let x =
        if bn_cmp (f_sqr m x0) xx = 0 then Some x0
        else begin
          let x1 = f_mul m x0 (Lazy.force ed_i) in
          if bn_cmp (f_sqr m x1) xx = 0 then Some x1 else None
        end
      in
      match x with
      | None -> None
      | Some x ->
          let x_plain = mont_from m x in
          if bn_is_zero x_plain && sign = 1 then None
          else begin
            let x =
              if x_plain.(0) land 1 <> sign then f_sub m (f_zero m) x
              else x
            in
            Some (x, y, f_one m, f_mul m x y)
          end
    end
  end

let ed_reduce512 (hash : string) : bn =
  let l = Lazy.force ed_l_mont in
  let result = ref (Array.make l.ml 0) in
  for i = 511 downto 0 do
    result := bn_addmod !result !result l.mn;
    let byte = Char.code hash.[i / 8] in
    if (byte lsr (i mod 8)) land 1 = 1 then
      result := bn_addmod !result (bn_of_int 1 l.ml) l.mn
  done;
  !result

let ed_clamp (hash : string) : bn =
  let m = Lazy.force p25519_mont in
  let b = Bytes.of_string (String.sub hash 0 32) in
  Bytes.set b 0 (Char.chr (Char.code (Bytes.get b 0) land 248));
  Bytes.set b 31 (Char.chr ((Char.code (Bytes.get b 31) land 127) lor 64));
  bn_of_bytes_le (Bytes.to_string b) m.ml

let ed_public_key seed =
  let h = sha512 seed in
  ed_encode (ed_mul (ed_clamp h) (ed_base ()))

let ed_sign seed msg =
  let h = sha512 seed in
  let a = ed_clamp h in
  let pk = ed_encode (ed_mul a (ed_base ())) in
  let r = ed_reduce512 (sha512 (String.sub h 32 32 ^ msg)) in
  let r_enc = ed_encode (ed_mul r (ed_base ())) in
  let k = ed_reduce512 (sha512 (r_enc ^ pk ^ msg)) in
  let l = Lazy.force ed_l_mont in
  let a_mod_l = bn_reduce a l.mn in
  let s = bn_addmod r (bn_mulmod l k a_mod_l) l.mn in
  r_enc ^ bn_to_bytes_le s 32

let ed_verify pk msg sig_bytes =
  if String.length sig_bytes <> 64 then false
  else
    match (ed_decode pk, ed_decode (String.sub sig_bytes 0 32)) with
    | None, _ | _, None -> false
    | Some a_pt, Some r_pt ->
        let l = Lazy.force ed_l_mont in
        let s = bn_of_bytes_le (String.sub sig_bytes 32 32) l.ml in
        if bn_cmp s l.mn >= 0 then false
        else begin
          let k =
            ed_reduce512
              (sha512 (String.sub sig_bytes 0 32 ^ pk ^ msg))
          in
          let lhs = ed_mul s (ed_base ()) in
          let rhs = ed_add r_pt (ed_mul k a_pt) in
          ed_encode lhs = ed_encode rhs
        end

(* ---- RSA: PSS signing/verification, PKCS#1 v1.5 verification ---- *)

type rsa_crt = {
  crt_p : mont;
  crt_q : mont;
  crt_dp : string;
  crt_dq : string;
  crt_qinv : bn;
  crt_q_bytes : string;
}

type rsa_key = {
  rsa_n_bytes : string;
  rsa_e_bytes : string;
  rsa_d_bytes : string;
  rsa_k : int; (* modulus length in bytes *)
  rsa_mont : mont;
  rsa_crt : rsa_crt option;
  rsa_pss_key : bool; (* SPKI algorithm id-RSASSA-PSS *)
}

let rsa_private_op key input =
  let k = key.rsa_k in
  let input =
    if String.length input < k then
      String.make (k - String.length input) '\000' ^ input
    else input
  in
  match key.rsa_crt with
  | None ->
      let base = bn_of_bytes_be input key.rsa_mont.ml in
      bn_to_bytes_be (bn_modexp key.rsa_mont base key.rsa_d_bytes) k
  | Some crt ->
      let c = bn_of_bytes_be input (max key.rsa_mont.ml crt.crt_p.ml) in
      let m1 =
        bn_modexp crt.crt_p (bn_reduce c crt.crt_p.mn) crt.crt_dp
      in
      let m2 =
        bn_modexp crt.crt_q (bn_reduce c crt.crt_q.mn) crt.crt_dq
      in
      let m2_mod_p = bn_reduce m2 crt.crt_p.mn in
      let diff = bn_submod m1 m2_mod_p crt.crt_p.mn in
      let h = bn_mulmod crt.crt_p crt.crt_qinv diff in
      let q_bn = bn_of_bytes_be crt.crt_q_bytes crt.crt_q.ml in
      let result = bn_add_plain m2 (bn_mul_plain h q_bn) in
      bn_to_bytes_be result k

let rsa_public_op n_bytes e_bytes input =
  let k = String.length n_bytes in
  let m = mont_of_bytes_be n_bytes in
  let base = bn_of_bytes_be input m.ml in
  if bn_cmp base m.mn >= 0 then None
  else Some (bn_to_bytes_be (bn_modexp m base e_bytes) k)

let rsa_pss_sign key hash_code msg rng =
  let hlen = hash_len_of_code hash_code in
  let n_bn = bn_of_bytes_be key.rsa_n_bytes key.rsa_mont.ml in
  let em_bits = bn_bitlen n_bn - 1 in
  let em_len = (em_bits + 7) / 8 in
  if em_len < (2 * hlen) + 2 then None
  else begin
    let digest = hash_of_code hash_code in
    let m_hash = digest msg in
    let salt = rng hlen in
    let h = digest (String.make 8 '\000' ^ m_hash ^ salt) in
    let ps_len = em_len - hlen - hlen - 2 in
    let db = String.make ps_len '\000' ^ "\x01" ^ salt in
    let mask = mgf1 hash_code h (em_len - hlen - 1) in
    let masked = Bytes.of_string (xor_bytes db mask) in
    let excess = (8 * em_len) - em_bits in
    if excess > 0 then
      Bytes.set masked 0
        (Char.chr
           (Char.code (Bytes.get masked 0)
            land (0xff lsr excess)));
    let em = Bytes.to_string masked ^ h ^ "\xbc" in
    Some (rsa_private_op key em)
  end

let rsa_pss_verify n_bytes e_bytes hash_code msg sig_bytes =
  let k = String.length n_bytes in
  if String.length sig_bytes <> k then false
  else
    match rsa_public_op n_bytes e_bytes sig_bytes with
    | None -> false
    | Some em_full ->
        let n_bn = bn_of_bytes_be n_bytes ((k * 8 + 29) / 30) in
        let em_bits = bn_bitlen n_bn - 1 in
        let em_len = (em_bits + 7) / 8 in
        let hlen = hash_len_of_code hash_code in
        if em_len < hlen + 2 then false
        else begin
          let lead = k - em_len in
          let lead_ok =
            let ok = ref true in
            for i = 0 to lead - 1 do
              if em_full.[i] <> '\000' then ok := false
            done;
            !ok
          in
          let em = String.sub em_full lead em_len in
          if not lead_ok || em.[em_len - 1] <> '\xbc' then false
          else begin
            let masked_db = String.sub em 0 (em_len - hlen - 1) in
            let h = String.sub em (em_len - hlen - 1) hlen in
            let excess = (8 * em_len) - em_bits in
            let top_ok =
              excess = 0
              || Char.code masked_db.[0] lsr (8 - excess) = 0
            in
            if not top_ok then false
            else begin
              let mask = mgf1 hash_code h (em_len - hlen - 1) in
              let db = Bytes.of_string (xor_bytes masked_db mask) in
              if excess > 0 then
                Bytes.set db 0
                  (Char.chr
                     (Char.code (Bytes.get db 0) land (0xff lsr excess)));
              let db = Bytes.to_string db in
              (* DB = PS(0x00..) || 0x01 || salt *)
              let rec find_one i =
                if i >= String.length db then None
                else if db.[i] = '\x01' then Some i
                else if db.[i] = '\000' then find_one (i + 1)
                else None
              in
              match find_one 0 with
              | None -> false
              | Some i ->
                  let salt =
                    String.sub db (i + 1) (String.length db - i - 1)
                  in
                  let digest = hash_of_code hash_code in
                  let h' =
                    digest (String.make 8 '\000' ^ digest msg ^ salt)
                  in
                  h' = h
            end
          end
        end

let rsa_pkcs1_verify n_bytes e_bytes hash_code msg sig_bytes =
  let k = String.length n_bytes in
  if String.length sig_bytes <> k then false
  else
    match rsa_public_op n_bytes e_bytes sig_bytes with
    | None -> false
    | Some em ->
        let prefix =
          match hash_code with
          | 0 -> bytes_of_hex "3031300d060960864801650304020105000420"
          | 1 -> bytes_of_hex "3041300d060960864801650304020205000430"
          | _ -> bytes_of_hex "3051300d060960864801650304020305000440"
        in
        let t = prefix ^ (hash_of_code hash_code) msg in
        let ps_len = k - String.length t - 3 in
        ps_len >= 8
        && em = "\x00\x01" ^ String.make ps_len '\xff' ^ "\x00" ^ t

let rsa_pkcs1_sign key hash_code msg =
  let k = key.rsa_k in
  let prefix =
    match hash_code with
    | 0 -> bytes_of_hex "3031300d060960864801650304020105000420"
    | 1 -> bytes_of_hex "3041300d060960864801650304020205000430"
    | _ -> bytes_of_hex "3051300d060960864801650304020305000440"
  in
  let t = prefix ^ (hash_of_code hash_code) msg in
  let ps_len = k - String.length t - 3 in
  if ps_len < 8 then None
  else
    Some
      (rsa_private_op key
         ("\x00\x01" ^ String.make ps_len '\xff' ^ "\x00" ^ t))

(* ---- DER ---- *)

type der = { d_tag : int; d_content : string; d_full : string }

let der_read (s : string) (pos : int ref) : der option =
  let n = String.length s in
  if !pos + 2 > n then None
  else begin
    let tag = Char.code s.[!pos] in
    let len_byte = Char.code s.[!pos + 1] in
    let header_len, length =
      if len_byte < 0x80 then (2, len_byte)
      else begin
        let nbytes = len_byte land 0x7f in
        if nbytes = 0 || nbytes > 4 || !pos + 2 + nbytes > n then (0, -1)
        else begin
          let v = ref 0 in
          for i = 0 to nbytes - 1 do
            v := (!v lsl 8) lor Char.code s.[!pos + 2 + i]
          done;
          (2 + nbytes, !v)
        end
      end
    in
    if length < 0 || !pos + header_len + length > n then None
    else begin
      let start = !pos in
      pos := start + header_len + length;
      Some
        { d_tag = tag;
          d_content = String.sub s (start + header_len) length;
          d_full = String.sub s start (header_len + length) }
    end
  end

let der_children (content : string) : der list option =
  let pos = ref 0 in
  let acc = ref [] in
  let ok = ref true in
  while !ok && !pos < String.length content do
    match der_read content pos with
    | Some el -> acc := el :: !acc
    | None -> ok := false
  done;
  if !ok then Some (List.rev !acc) else None

let der_top (s : string) (tag : int) : der option =
  let pos = ref 0 in
  match der_read s pos with
  | Some el when el.d_tag = tag && !pos = String.length s -> Some el
  | _ -> None

let oid_decode (content : string) : int list option =
  if content = "" then None
  else begin
    let first = Char.code content.[0] in
    let arc0, arc1 =
      if first < 40 then (0, first)
      else if first < 80 then (1, first - 40)
      else (2, first - 80)
    in
    let arcs = ref [ arc1; arc0 ] in
    let v = ref 0 in
    let in_arc = ref false in
    for i = 1 to String.length content - 1 do
      let b = Char.code content.[i] in
      v := (!v lsl 7) lor (b land 0x7f);
      in_arc := true;
      if b land 0x80 = 0 then begin
        arcs := !v :: !arcs;
        v := 0;
        in_arc := false
      end
    done;
    if !in_arc then None else Some (List.rev !arcs)
  end

let oid_string arcs = String.concat "." (List.map string_of_int arcs)

(* ---- PEM ---- *)

let find_sub_from s sub start =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else go (i + 1)
  in
  if start < 0 then None else go start

let base64_decode (s : string) : string option =
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  let clean = Buffer.create (String.length s) in
  let ok = ref true in
  String.iter
    (fun c ->
       match c with
       | ' ' | '\t' | '\r' | '\n' -> ()
       | '=' -> Buffer.add_char clean c
       | c -> if value c >= 0 then Buffer.add_char clean c else ok := false)
    s;
  let s = Buffer.contents clean in
  let n = String.length s in
  if not !ok || n mod 4 = 1 then None
  else begin
    let pad =
      if n >= 2 && s.[n - 1] = '=' && s.[n - 2] = '=' then 2
      else if n >= 1 && s.[n - 1] = '=' then 1
      else 0
    in
    (* '=' anywhere but the padding is invalid *)
    let inner_pad = ref false in
    for i = 0 to n - pad - 1 do
      if s.[i] = '=' then inner_pad := true
    done;
    if !inner_pad || (pad > 0 && n mod 4 <> 0) then None
    else begin
      let out = Buffer.create (n * 3 / 4) in
      let acc = ref 0 and nbits = ref 0 in
      for i = 0 to n - pad - 1 do
        acc := (!acc lsl 6) lor value s.[i];
        nbits := !nbits + 6;
        if !nbits >= 8 then begin
          nbits := !nbits - 8;
          Buffer.add_char out (Char.chr ((!acc lsr !nbits) land 0xff))
        end
      done;
      Some (Buffer.contents out)
    end
  end

let pem_blocks ~label pem =
  let begin_marker = "-----BEGIN " ^ label ^ "-----" in
  let end_marker = "-----END " ^ label ^ "-----" in
  let rec go start acc =
    match find_sub_from pem begin_marker start with
    | None -> Ok (List.rev acc)
    | Some bs ->
        let content_start = bs + String.length begin_marker in
        (match find_sub_from pem end_marker content_start with
         | None -> Error status_invalid
         | Some es ->
             let encoded =
               String.sub pem content_start (es - content_start)
             in
             (match base64_decode encoded with
              | None -> Error status_invalid
              | Some der ->
                  go (es + String.length end_marker) (der :: acc)))
  in
  go 0 []

(* ---- buffer registry (sci registered-string convention) ---- *)

type buffer_registry = { mutable br_slots : string option array }

let buffer_registry_create () = { br_slots = Array.make 0 None }

let buffer_register reg bytes =
  let rec find i =
    if i >= Array.length reg.br_slots then None
    else if reg.br_slots.(i) = None then Some i
    else find (i + 1)
  in
  match find 0 with
  | Some i ->
      reg.br_slots.(i) <- Some bytes;
      i + 1
  | None ->
      reg.br_slots <- Array.append reg.br_slots [| Some bytes |];
      Array.length reg.br_slots

let buffer_lookup reg handle =
  if handle <= 0 || handle > Array.length reg.br_slots then None
  else reg.br_slots.(handle - 1)

let buffer_data reg handle = buffer_lookup reg handle

let buffer_len reg handle =
  match buffer_lookup reg handle with
  | Some s -> String.length s
  | None -> 0

let buffer_free reg handle =
  if handle = 0 then status_ok
  else if handle < 0 || handle > Array.length reg.br_slots then
    status_invalid
  else
    match reg.br_slots.(handle - 1) with
    | None -> status_invalid
    | Some _ ->
        reg.br_slots.(handle - 1) <- None;
        status_ok

(* ---- ALPN ---- *)

let parse_alpn_csv csv =
  if csv = "" then Ok []
  else begin
    let trim s =
      let n = String.length s in
      let i = ref 0 and j = ref (n - 1) in
      while !i < n && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done;
      while !j >= !i && (s.[!j] = ' ' || s.[!j] = '\t') do decr j done;
      if !j < !i then "" else String.sub s !i (!j - !i + 1)
    in
    let pieces = List.map trim (String.split_on_char ',' csv) in
    if List.exists (fun p -> p = "" || String.length p > 255) pieces then
      Error status_invalid
    else Ok pieces
  end

let select_alpn ~server ~client =
  List.find_opt (fun proto -> List.mem proto client) server

(* ---- X.509 certificates ---- *)

let oid_rsa_encryption = [ 1; 2; 840; 113549; 1; 1; 1 ]
let oid_rsa_pss = [ 1; 2; 840; 113549; 1; 1; 10 ]
let oid_ec_public_key = [ 1; 2; 840; 10045; 2; 1 ]
let oid_ed25519 = [ 1; 3; 101; 112 ]
let oid_curve_p256 = [ 1; 2; 840; 10045; 3; 1; 7 ]
let oid_curve_p384 = [ 1; 3; 132; 0; 34 ]

let curve_of_oid = function
  | oid when oid = oid_curve_p256 -> Some (Lazy.force curve_p256)
  | oid when oid = oid_curve_p384 -> Some (Lazy.force curve_p384)
  | _ -> None

(* epoch seconds from UTCTime / GeneralizedTime DER element *)
let x509_time (el : der) : int64 option =
  let s = el.d_content in
  let digits_from i len =
    if i + len > String.length s then None
    else begin
      let v = ref 0 and ok = ref true in
      for j = 0 to len - 1 do
        let c = s.[i + j] in
        if c < '0' || c > '9' then ok := false
        else v := (!v * 10) + (Char.code c - Char.code '0')
      done;
      if !ok then Some !v else None
    end
  in
  let parse year_digits =
    match
      ( digits_from 0 year_digits,
        digits_from year_digits 2,
        digits_from (year_digits + 2) 2,
        digits_from (year_digits + 4) 2,
        digits_from (year_digits + 6) 2 )
    with
    | Some year, Some mon, Some day, Some hour, Some min ->
        let year =
          if year_digits = 2 then
            if year < 50 then 2000 + year else 1900 + year
          else year
        in
        let rest = year_digits + 8 in
        let sec, rest =
          match digits_from rest 2 with
          | Some sec -> (sec, rest + 2)
          | None -> (0, rest)
        in
        (* fractional seconds in GeneralizedTime *)
        let rest =
          if rest < String.length s && (s.[rest] = '.' || s.[rest] = ',')
          then begin
            let i = ref (rest + 1) in
            while !i < String.length s && s.[!i] >= '0' && s.[!i] <= '9' do
              incr i
            done;
            !i
          end else rest
        in
        let offset_min =
          if rest >= String.length s then Some 0
          else if s.[rest] = 'Z' then Some 0
          else if s.[rest] = '+' || s.[rest] = '-' then begin
            match (digits_from (rest + 1) 2, digits_from (rest + 3) 2) with
            | Some hh, Some mm ->
                let v = (hh * 60) + mm in
                Some (if s.[rest] = '+' then v else -v)
            | _ -> None
          end else None
        in
        (match offset_min with
         | None -> None
         | Some offset ->
             (* days since epoch, Howard Hinnant's algorithm *)
             let y = if mon <= 2 then year - 1 else year in
             let era = if y >= 0 then y / 400 else (y - 399) / 400 in
             let yoe = y - (era * 400) in
             let mp = (mon + 9) mod 12 in
             let doy = ((153 * mp) + 2) / 5 + day - 1 in
             let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
             let days = (era * 146097) + doe - 719468 in
             Some
               (Int64.sub
                  (Int64.add
                     (Int64.mul (Int64.of_int days) 86400L)
                     (Int64.of_int ((hour * 3600) + (min * 60) + sec)))
                  (Int64.mul (Int64.of_int offset) 60L)))
    | _ -> None
  in
  match el.d_tag with
  | 0x17 -> parse 2
  | 0x18 -> parse 4
  | _ -> None

type cert = {
  cert_der : string;
  cert_tbs : string;
  cert_serial : string; (* raw INTEGER content *)
  cert_issuer : string; (* full DER of issuer Name *)
  cert_subject : string;
  cert_not_before : int64;
  cert_not_after : int64;
  cert_spki_alg : int list;
  cert_spki_params : der option;
  cert_spki_pub : string; (* BIT STRING payload *)
  cert_sig_alg : int list;
  cert_sig_params : der option;
  cert_sig : string;
  cert_san_dns : string list;
  cert_san_ip : string list; (* raw address bytes *)
  cert_common_name : string;
  cert_is_ca : bool;
  cert_path_len : int option;
  cert_eku : int list list option;
  cert_ext_bad : bool;
}

let utf8_of_codepoint buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end else begin
    Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end

let directory_string (el : der) : string =
  match el.d_tag with
  | 0x1e ->
      (* BMPString: UTF-16BE *)
      let buf = Buffer.create (String.length el.d_content) in
      let n = String.length el.d_content / 2 in
      let unit i = u16 el.d_content (2 * i) in
      let i = ref 0 in
      while !i < n do
        let u = unit !i in
        if u >= 0xd800 && u <= 0xdbff && !i + 1 < n then begin
          let u2 = unit (!i + 1) in
          if u2 >= 0xdc00 && u2 <= 0xdfff then begin
            utf8_of_codepoint buf
              (0x10000 + ((u - 0xd800) lsl 10) + (u2 - 0xdc00));
            i := !i + 2
          end else begin
            utf8_of_codepoint buf u;
            incr i
          end
        end else begin
          utf8_of_codepoint buf u;
          incr i
        end
      done;
      Buffer.contents buf
  | 0x1c ->
      (* UniversalString: UTF-32BE *)
      let buf = Buffer.create (String.length el.d_content) in
      for i = 0 to (String.length el.d_content / 4) - 1 do
        let cp =
          (u8 el.d_content (4 * i) lsl 24)
          lor (u8 el.d_content ((4 * i) + 1) lsl 16)
          lor (u8 el.d_content ((4 * i) + 2) lsl 8)
          lor u8 el.d_content ((4 * i) + 3)
        in
        utf8_of_codepoint buf cp
      done;
      Buffer.contents buf
  | _ -> el.d_content

let name_attr_short_name = function
  | [ 2; 5; 4; 3 ] -> "CN"
  | [ 2; 5; 4; 4 ] -> "SN"
  | [ 2; 5; 4; 5 ] -> "serialNumber"
  | [ 2; 5; 4; 6 ] -> "C"
  | [ 2; 5; 4; 7 ] -> "L"
  | [ 2; 5; 4; 8 ] -> "ST"
  | [ 2; 5; 4; 9 ] -> "street"
  | [ 2; 5; 4; 10 ] -> "O"
  | [ 2; 5; 4; 11 ] -> "OU"
  | [ 2; 5; 4; 12 ] -> "title"
  | [ 2; 5; 4; 17 ] -> "postalCode"
  | [ 2; 5; 4; 42 ] -> "GN"
  | [ 2; 5; 4; 97 ] -> "organizationIdentifier"
  | [ 1; 2; 840; 113549; 1; 9; 1 ] -> "emailAddress"
  | [ 0; 9; 2342; 19200300; 100; 1; 25 ] -> "DC"
  | [ 0; 9; 2342; 19200300; 100; 1; 1 ] -> "UID"
  | oid -> oid_string oid

(* OpenSSL X509_NAME_print_ex spaced display form (XN_FLAG_ONELINE
   preset pinned in sci as 0x82031f): "CN = localhost, O = Acme",
   multi-valued RDNs joined with " + ". *)
let render_name (name_der : string) : string =
  match der_top name_der 0x30 with
  | None -> ""
  | Some seq -> (
      match der_children seq.d_content with
      | None -> ""
      | Some rdns ->
          let escape_value v =
            let buf = Buffer.create (String.length v + 4) in
            String.iteri
              (fun i ch ->
                 match ch with
                 | ',' | '+' | '"' | '\\' | '<' | '>' | ';' ->
                     Buffer.add_char buf '\\';
                     Buffer.add_char buf ch
                 | '#' when i = 0 -> Buffer.add_string buf "\\#"
                 | ' ' when i = 0 || i = String.length v - 1 ->
                     Buffer.add_string buf "\\ "
                 | ch when Char.code ch < 0x20 ->
                     Buffer.add_string buf
                       (Printf.sprintf "\\%02X" (Char.code ch))
                 | ch -> Buffer.add_char buf ch)
              v;
            Buffer.contents buf
          in
          let render_rdn rdn =
            match der_children rdn.d_content with
            | None -> ""
            | Some atvs ->
                String.concat " + "
                  (List.filter_map
                     (fun atv ->
                        match der_children atv.d_content with
                        | Some [ oid_el; value_el ]
                          when oid_el.d_tag = 0x06 -> (
                            match oid_decode oid_el.d_content with
                            | Some oid ->
                                Some
                                  (name_attr_short_name oid ^ " = "
                                  ^ escape_value
                                      (directory_string value_el))
                            | None -> None)
                        | _ -> None)
                     atvs)
          in
          String.concat ", " (List.map render_rdn rdns))

let common_name_of_name (name_der : string) : string =
  match der_top name_der 0x30 with
  | None -> ""
  | Some seq -> (
      match der_children seq.d_content with
      | None -> ""
      | Some rdns ->
          let found = ref "" in
          List.iter
            (fun rdn ->
               match der_children rdn.d_content with
               | None -> ()
               | Some atvs ->
                   List.iter
                     (fun atv ->
                        match der_children atv.d_content with
                        | Some [ oid_el; value_el ]
                          when oid_el.d_tag = 0x06
                               && oid_decode oid_el.d_content
                                  = Some [ 2; 5; 4; 3 ]
                               && !found = "" ->
                            found := directory_string value_el
                        | _ -> ())
                     atvs)
            rdns;
          !found)

let parse_cert (der_bytes : string) : cert option =
  match der_top der_bytes 0x30 with
  | None -> None
  | Some outer -> (
      match der_children outer.d_content with
      | Some [ tbs; alg; sigbits ]
        when sigbits.d_tag = 0x03 && String.length sigbits.d_content > 0
             && sigbits.d_content.[0] = '\000' -> (
          match (der_children alg.d_content, der_children tbs.d_content) with
          | Some (alg_oid :: alg_rest), Some kids
            when alg_oid.d_tag = 0x06 -> (
              let kids =
                match kids with
                | v :: rest when v.d_tag = 0xa0 -> rest
                | _ -> kids
              in
              match kids with
              | serial :: _tbsalg :: issuer :: validity :: subject :: spki
                :: rest -> (
                  match
                    ( der_children validity.d_content,
                      der_children spki.d_content,
                      oid_decode alg_oid.d_content )
                  with
                  | Some [ nb; na ], Some [ spki_alg_seq; spki_bits ],
                    Some sig_alg -> (
                      (* SPKI ::= SEQUENCE { AlgorithmIdentifier,
                         BIT STRING }; the identifier is a SEQUENCE
                         { OID, params OPTIONAL } *)
                      let spki_oid, spki_params =
                        match der_children spki_alg_seq.d_content with
                        | Some (oid_el :: params) -> (oid_el, params)
                        | _ -> (spki_alg_seq, [])
                      in
                      let spki_params =
                        match spki_params with
                        | p :: _ -> Some p
                        | [] -> None
                      in
                      match
                        ( x509_time nb,
                          x509_time na,
                          oid_decode spki_oid.d_content )
                      with
                      | Some not_before, Some not_after, Some spki_alg
                        when spki_oid.d_tag = 0x06
                             && spki_bits.d_tag = 0x03
                             && String.length spki_bits.d_content > 0
                             && spki_bits.d_content.[0] = '\000' ->
                          let san_dns = ref [] in
                          let san_ip = ref [] in
                          let is_ca = ref false in
                          let path_len = ref None in
                          let eku = ref None in
                          let ext_bad = ref false in
                          let seen_bc = ref false in
                          let seen_eku = ref false in
                          List.iter
                            (fun e ->
                               if e.d_tag = 0xa3 then
                                 match der_children e.d_content with
                                 | Some [ exts ] -> (
                                     match der_children exts.d_content with
                                     | Some ext_list ->
                                         List.iter
                                           (fun ext ->
                                              match
                                                der_children ext.d_content
                                              with
                                              | Some (oid_el :: vals) ->
                                                  (match
                                                     List.find_opt
                                                       (fun v ->
                                                          v.d_tag = 0x04)
                                                       vals
                                                   with
                                                   | Some v
                                                     when oid_decode oid_el.d_content = Some [2;5;29;19] -> (
                                                       if !seen_bc then ext_bad := true;
                                                       seen_bc := true;
                                                       match der_top v.d_content 0x30 with
                                                       | Some seq -> (
                                                           match der_children seq.d_content with
                                                           | Some kids ->
                                                               List.iter (fun k ->
                                                                 if k.d_tag = 0x01 then is_ca := k.d_content <> "\000"
                                                                 else if k.d_tag = 0x02 then begin
                                                                   let c = k.d_content in
                                                                   if c = "" || Char.code c.[0] >= 0x80 || String.length c > 4 then ext_bad := true
                                                                   else begin let vv = ref 0 in String.iter (fun ch -> vv := (!vv lsl 8) lor Char.code ch) c; path_len := Some !vv end
                                                                 end else ext_bad := true) kids
                                                           | None -> ext_bad := true)
                                                       | None -> ext_bad := true)
                                                   | Some v
                                                     when oid_decode oid_el.d_content = Some [2;5;29;37] -> (
                                                       if !seen_eku then ext_bad := true;
                                                       seen_eku := true;
                                                       match der_top v.d_content 0x30 with
                                                       | Some seq -> (
                                                           match der_children seq.d_content with
                                                           | Some ((_ :: _) as oids) ->
                                                               let dec = List.map (fun o -> if o.d_tag = 0x06 then oid_decode o.d_content else None) oids in
                                                               if List.exists (fun d -> d = None) dec then ext_bad := true
                                                               else eku := Some (List.map Option.get dec)
                                                           | _ -> ext_bad := true)
                                                       | None -> ext_bad := true)
                                                   | Some v
                                                     when oid_decode oid_el.d_content = Some [2;5;29;17] -> (
                                                       match
                                                         der_top v.d_content
                                                           0x30
                                                       with
                                                       | Some names_seq -> (
                                                           match
                                                             der_children
                                                               names_seq
                                                                 .d_content
                                                           with
                                                           | Some names ->
                                                               List.iter
                                                                 (fun gn ->
                                                                    if
                                                                      gn.d_tag
                                                                      = 0x82
                                                                    then
                                                                      san_dns
                                                                      :=
                                                                        gn
                                                                          .d_content
                                                                        :: !san_dns
                                                                    else if
                                                                      gn.d_tag
                                                                      = 0x87
                                                                    then
                                                                      san_ip
                                                                      :=
                                                                        gn
                                                                          .d_content
                                                                        :: !san_ip)
                                                                 names
                                                           | None -> ())
                                                       | None -> ())
                                                   | Some _ -> ()
                                                   | None -> ())
                                              | _ -> ())
                                           ext_list
                                     | None -> ())
                                 | _ -> ())
                            rest;
                          Some
                            { cert_der = der_bytes;
                              cert_tbs = tbs.d_full;
                              cert_serial = serial.d_content;
                              cert_issuer = issuer.d_full;
                              cert_subject = subject.d_full;
                              cert_not_before = not_before;
                              cert_not_after = not_after;
                              cert_spki_alg = spki_alg;
                              cert_spki_params = spki_params;
                              cert_spki_pub =
                                String.sub spki_bits.d_content 1
                                  (String.length spki_bits.d_content - 1);
                              cert_sig_alg = sig_alg;
                              cert_sig_params =
                                (match alg_rest with
                                 | p :: _ -> Some p
                                 | [] -> None);
                              cert_sig =
                                String.sub sigbits.d_content 1
                                  (String.length sigbits.d_content - 1);
                              cert_san_dns = List.rev !san_dns;
                              cert_san_ip = List.rev !san_ip;
                              cert_common_name =
                                common_name_of_name subject.d_full;
                              cert_is_ca = !is_ca;
                              cert_path_len = !path_len;
                              cert_eku = !eku;
                              cert_ext_bad = !ext_bad }
                      | _ -> None)
                  | _ -> None)
              | _ -> None)
          | _ -> None)
      | _ -> None)

let peer_cert_chain_json_of_ders ders =
  let buf = Buffer.create 512 in
  Buffer.add_string buf "{\"certificates\":[";
  List.iteri
    (fun i der_bytes ->
       if i > 0 then Buffer.add_char buf ',';
       match parse_cert der_bytes with
       | None ->
           (* sci skips entries OpenSSL cannot re-encode; a DER blob
              that reached us always re-encodes, so this is only a
              defensive shape *)
           Buffer.add_string buf
             (Printf.sprintf
                "{\"subject\":\"\",\"issuer\":\"\",\
                 \"sha256_fingerprint\":\"%s\",\"fields_parsed\":false}"
                (hex_upper ~colon:true (sha256 der_bytes)))
       | Some cert ->
           Buffer.add_string buf "{\"subject\":\"";
           Buffer.add_string buf
             (json_escape (render_name cert.cert_subject));
           Buffer.add_string buf "\",\"issuer\":\"";
           Buffer.add_string buf
             (json_escape (render_name cert.cert_issuer));
           Buffer.add_string buf "\",\"sha256_fingerprint\":\"";
           Buffer.add_string buf
             (hex_upper ~colon:true (sha256 der_bytes));
           Buffer.add_string buf "\",\"common_name\":\"";
           Buffer.add_string buf (json_escape cert.cert_common_name);
           Buffer.add_string buf "\",\"san_dns\":[";
           List.iteri
             (fun j name ->
                if j > 0 then Buffer.add_char buf ',';
                Buffer.add_char buf '"';
                Buffer.add_string buf (json_escape name);
                Buffer.add_char buf '"')
             cert.cert_san_dns;
           Buffer.add_string buf "],\"san_ip\":[";
           List.iteri
             (fun j ip ->
                if j > 0 then Buffer.add_char buf ',';
                Buffer.add_char buf '"';
                if String.length ip = 4 then
                  Buffer.add_string buf
                    (Printf.sprintf "%d.%d.%d.%d" (u8 ip 0) (u8 ip 1)
                       (u8 ip 2) (u8 ip 3))
                else
                  Buffer.add_string buf (hex_upper ~colon:true ip);
                Buffer.add_char buf '"')
             cert.cert_san_ip;
           Buffer.add_string buf
             (Printf.sprintf
                "],\"not_before\":%Ld,\"not_after\":%Ld,\
                 \"serial_hex\":\"%s\"}"
                cert.cert_not_before cert.cert_not_after
                (hex_upper cert.cert_serial)))
    ders;
  Buffer.add_string buf "]}";
  Buffer.contents buf

(* ---- private / public keys ---- *)

type private_key =
  | Rsa_key of rsa_key
  | Ec_key of curve * string * string (* curve, d bytes, pub point *)
  | Ed_key of string * string (* seed, public key *)

type public_key =
  | Rsa_pub of string * string * bool (* n, e, pss-key *)
  | Ec_pub of curve * string (* curve, point *)
  | Ed_pub of string

let int_bytes (el : der) : string option =
  if el.d_tag <> 0x02 || el.d_content = "" then None
  else if Char.code el.d_content.[0] >= 0x80 then None (* negative *)
  else begin
    let s = el.d_content in
    let rec strip i =
      if i < String.length s - 1 && s.[i] = '\000' then strip (i + 1)
      else i
    in
    let i = strip 0 in
    Some (String.sub s i (String.length s - i))
  end

let parse_rsa_private (der_bytes : string) (pss_key : bool) :
    rsa_key option =
  match der_top der_bytes 0x30 with
  | None -> None
  | Some seq -> (
      match der_children seq.d_content with
      | Some (version :: n :: e :: d :: p :: q :: dp :: dq :: qinv :: _)
        when version.d_content = "\000" -> (
          match
            ( int_bytes n, int_bytes e, int_bytes d, int_bytes p,
              int_bytes q, int_bytes dp, int_bytes dq, int_bytes qinv )
          with
          | ( Some n_b, Some e_b, Some d_b, Some p_b, Some q_b, Some dp_b,
              Some dq_b, Some qinv_b ) ->
              let crt_p = mont_of_bytes_be p_b in
              Some
                { rsa_n_bytes = n_b;
                  rsa_e_bytes = e_b;
                  rsa_d_bytes = d_b;
                  rsa_k = String.length n_b;
                  rsa_mont = mont_of_bytes_be n_b;
                  rsa_crt =
                    Some
                      { crt_p;
                        crt_q = mont_of_bytes_be q_b;
                        crt_dp = dp_b;
                        crt_dq = dq_b;
                        crt_qinv = bn_of_bytes_be qinv_b crt_p.ml;
                        crt_q_bytes = q_b };
                  rsa_pss_key = pss_key }
          | _ -> None)
      | _ -> None)

let parse_ec_private (der_bytes : string) (curve : curve) :
    private_key option =
  match der_top der_bytes 0x30 with
  | None -> None
  | Some seq -> (
      match der_children seq.d_content with
      | Some (_version :: d_el :: _) when d_el.d_tag = 0x04 ->
          let d_raw = d_el.d_content in
          if String.length d_raw > curve.cbytes + 1 then None
          else begin
            let d =
              if String.length d_raw >= curve.cbytes then
                String.sub d_raw
                  (String.length d_raw - curve.cbytes)
                  curve.cbytes
              else
                String.make (curve.cbytes - String.length d_raw) '\000'
                ^ d_raw
            in
            match ec_pub_of_priv curve d with
            | Some pub -> Some (Ec_key (curve, d, pub))
            | None -> None
          end
      | _ -> None)

let parse_private_key (label : string) (der_bytes : string) :
    private_key option =
  match label with
  | "RSA PRIVATE KEY" ->
      (match parse_rsa_private der_bytes false with
       | Some k -> Some (Rsa_key k)
       | None -> None)
  | "EC PRIVATE KEY" -> (
      (* curve from the [0] parameters element *)
      match der_top der_bytes 0x30 with
      | None -> None
      | Some seq -> (
          match der_children seq.d_content with
          | Some (_version :: _d :: rest) ->
              let curve =
                List.find_map
                  (fun el ->
                     if el.d_tag = 0xa0 then
                       match der_children el.d_content with
                       | Some [ oid_el ] when oid_el.d_tag = 0x06 -> (
                           match oid_decode oid_el.d_content with
                           | Some oid -> curve_of_oid oid
                           | None -> None)
                       | _ -> None
                     else None)
                  rest
              in
              (match curve with
               | Some curve -> parse_ec_private der_bytes curve
               | None -> None)
          | _ -> None))
  | "PRIVATE KEY" -> (
      (* PKCS#8 *)
      match der_top der_bytes 0x30 with
      | None -> None
      | Some seq -> (
          match der_children seq.d_content with
          | Some (_version :: alg :: key_el :: _)
            when key_el.d_tag = 0x04 -> (
              match der_children alg.d_content with
              | Some (oid_el :: params) when oid_el.d_tag = 0x06 -> (
                  match oid_decode oid_el.d_content with
                  | Some oid when oid = oid_rsa_encryption -> (
                      match parse_rsa_private key_el.d_content false with
                      | Some k -> Some (Rsa_key k)
                      | None -> None)
                  | Some oid when oid = oid_rsa_pss -> (
                      match parse_rsa_private key_el.d_content true with
                      | Some k -> Some (Rsa_key k)
                      | None -> None)
                  | Some oid when oid = oid_ec_public_key -> (
                      match params with
                      | curve_el :: _ when curve_el.d_tag = 0x06 -> (
                          match oid_decode curve_el.d_content with
                          | Some curve_oid -> (
                              match curve_of_oid curve_oid with
                              | Some curve ->
                                  parse_ec_private key_el.d_content curve
                              | None -> None)
                          | None -> None)
                      | _ -> None)
                  | Some oid when oid = oid_ed25519 -> (
                      (* privateKey OCTET STRING wraps CurvePrivateKey *)
                      match der_top key_el.d_content 0x04 with
                      | Some seed_el
                        when String.length seed_el.d_content = 32 ->
                          Some
                            (Ed_key
                               ( seed_el.d_content,
                                 ed_public_key seed_el.d_content ))
                      | _ -> None)
                  | _ -> None)
              | _ -> None)
          | _ -> None))
  | _ -> None

let public_key_of_cert (cert : cert) : public_key option =
  if cert.cert_spki_alg = oid_rsa_encryption
     || cert.cert_spki_alg = oid_rsa_pss
  then
    match der_top cert.cert_spki_pub 0x30 with
    | Some seq -> (
        match der_children seq.d_content with
        | Some [ n; e ] -> (
            match (int_bytes n, int_bytes e) with
            | Some n_b, Some e_b ->
                Some
                  (Rsa_pub
                     (n_b, e_b, cert.cert_spki_alg = oid_rsa_pss))
            | _ -> None)
        | _ -> None)
    | None -> None
  else if cert.cert_spki_alg = oid_ec_public_key then
    match cert.cert_spki_params with
    | Some params when params.d_tag = 0x06 -> (
        match oid_decode params.d_content with
        | Some oid -> (
            match curve_of_oid oid with
            | Some curve ->
                if ec_parse_pub curve cert.cert_spki_pub <> None then
                  Some (Ec_pub (curve, cert.cert_spki_pub))
                else None
            | None -> None)
        | None -> None)
    | _ -> None
  else if cert.cert_spki_alg = oid_ed25519 then
    if String.length cert.cert_spki_pub = 32 then
      Some (Ed_pub cert.cert_spki_pub)
    else None
  else None

let key_matches_cert (key : private_key) (cert : cert) : bool =
  match (key, public_key_of_cert cert) with
  | Rsa_key k, Some (Rsa_pub (n, e, pss)) ->
      n = k.rsa_n_bytes && e = k.rsa_e_bytes && pss = k.rsa_pss_key
  | Ec_key (curve, _, pub), Some (Ec_pub (curve', pub')) ->
      curve.cname = curve'.cname && pub = pub'
  | Ed_key (_, pub), Some (Ed_pub pub') -> pub = pub'
  | _ -> false

let ecdsa_verify curve pub_point hash_code msg sig_der =
  match (ec_parse_pub curve pub_point, der_top sig_der 0x30) with
  | Some q, Some seq -> (
      match der_children seq.d_content with
      | Some [ r_el; s_el ] -> (
          match (int_bytes r_el, int_bytes s_el) with
          | Some r_b, Some s_b ->
              let r = bn_of_bytes_be r_b curve.cn.ml in
              let s = bn_of_bytes_be s_b curve.cn.ml in
              if bn_is_zero r || bn_cmp r curve.cn.mn >= 0 || bn_is_zero s
                 || bn_cmp s curve.cn.mn >= 0
              then false
              else begin
                let z =
                  ec_z_of_hash curve ((hash_of_code hash_code) msg)
                in
                let w = bn_inv_prime curve.cn s in
                let u1 = bn_mulmod curve.cn z w in
                let u2 = bn_mulmod curve.cn r w in
                let pt =
                  ec_add curve
                    (ec_mul curve u1 (ec_generator curve))
                    (ec_mul curve u2 q)
                in
                match ec_to_affine curve pt with
                | None -> false
                | Some (x, _) -> bn_cmp (bn_reduce x curve.cn.mn) r = 0
              end
          | _ -> false)
      | _ -> false)
  | _ -> false

(* hash code from a digestAlgorithm OID, for RSASSA-PSS parameters *)
let hash_code_of_oid = function
  | [ 2; 16; 840; 1; 101; 3; 4; 2; 1 ] -> Some 0
  | [ 2; 16; 840; 1; 101; 3; 4; 2; 2 ] -> Some 1
  | [ 2; 16; 840; 1; 101; 3; 4; 2; 3 ] -> Some 2
  | _ -> None

let pss_hash_code_of_params (params : der option) : int option =
  match params with
  | Some p when p.d_tag = 0x30 -> (
      match der_children p.d_content with
      | Some elems ->
          List.find_map
            (fun el ->
               if el.d_tag = 0xa0 then
                 match der_children el.d_content with
                 | Some [ alg ] -> (
                     match der_children alg.d_content with
                     | Some (oid_el :: _) when oid_el.d_tag = 0x06 -> (
                         match oid_decode oid_el.d_content with
                         | Some oid -> hash_code_of_oid oid
                         | None -> None)
                     | _ -> None)
                 | _ -> None
               else None)
            elems
      | None -> None)
  | _ -> None

(* Verify a certificate signature (or any X.509-style signature). *)
let verify_x509_signature (pub : public_key) (sig_alg : int list)
    (sig_params : der option) (msg : string) (sig_bytes : string) : bool =
  match (pub, sig_alg) with
  | Rsa_pub (n, e, _), [ 1; 2; 840; 113549; 1; 1; 11 ] ->
      rsa_pkcs1_verify n e 0 msg sig_bytes
  | Rsa_pub (n, e, _), [ 1; 2; 840; 113549; 1; 1; 12 ] ->
      rsa_pkcs1_verify n e 1 msg sig_bytes
  | Rsa_pub (n, e, _), [ 1; 2; 840; 113549; 1; 1; 13 ] ->
      rsa_pkcs1_verify n e 2 msg sig_bytes
  | Rsa_pub (n, e, _), oid when oid = oid_rsa_pss -> (
      match pss_hash_code_of_params sig_params with
      | Some code -> rsa_pss_verify n e code msg sig_bytes
      | None -> false)
  | Ec_pub (curve, point), [ 1; 2; 840; 10045; 4; 3; 2 ] ->
      ecdsa_verify curve point 0 msg sig_bytes
  | Ec_pub (curve, point), [ 1; 2; 840; 10045; 4; 3; 3 ] ->
      ecdsa_verify curve point 1 msg sig_bytes
  | Ec_pub (curve, point), [ 1; 2; 840; 10045; 4; 3; 4 ] ->
      ecdsa_verify curve point 2 msg sig_bytes
  | Ed_pub pub_bytes, oid when oid = oid_ed25519 ->
      ed_verify pub_bytes msg sig_bytes
  | _ -> false

(* Verify an ECDSA signature against a raw SubjectPublicKeyInfo DER
   (P-256 or P-384).  hash_code: 0=SHA-256, 1=SHA-384, 2=SHA-512.
   Used by the interp TLS client chain/CV verification, which
   previously only handled P-256 and so rejected chains anchored at
   P-384 roots (e.g. GTS Root R4). *)
let ecdsa_verify_spki ~spki ~hash_code msg sig_der =
  match der_top spki 0x30 with
  | None -> false
  | Some outer -> (
      match der_children outer.d_content with
      | Some [ alg_seq; bits ] -> (
          match der_children alg_seq.d_content with
          | Some (oid_el :: params)
            when oid_el.d_tag = 0x06 && bits.d_tag = 0x03
                 && String.length bits.d_content > 0
                 && bits.d_content.[0] = '\000' -> (
              match oid_decode oid_el.d_content with
              | Some oid when oid = oid_ec_public_key -> (
                  let curve =
                    match params with
                    | p :: _ when p.d_tag = 0x06 -> (
                        match oid_decode p.d_content with
                        | Some coid -> curve_of_oid coid
                        | None -> None)
                    | _ -> None
                  in
                  match curve with
                  | Some curve ->
                      let point =
                        String.sub bits.d_content 1
                          (String.length bits.d_content - 1)
                      in
                      ecdsa_verify curve point hash_code msg sig_der
                  | None -> false)
              | _ -> false)
          | _ -> false)
      | _ -> false)

(* ---- server context ---- *)

type ctx = {
  ctx_chain : string list; (* DER, leaf first *)
  ctx_key : private_key;
  ctx_key_matches : bool;
  mutable ctx_alpn_list : string list;
  mutable ctx_min_version : int;
  mutable ctx_max_version : int;
  mutable ctx_require_client : bool;
  mutable ctx_client_anchors : cert list;
}

let ctx_alpn ctx = ctx.ctx_alpn_list
let ctx_version_bounds ctx = (ctx.ctx_min_version, ctx.ctx_max_version)
let ctx_requires_client_cert ctx = ctx.ctx_require_client

(* Shared constructor.  [pem_error] is the status for PEM-structural
   failures (-22 for create_memory, -5 for the file variant where
   OpenSSL reports every load failure as IO); DER/key/mismatch
   failures are always -5.  [chain] keeps extra CERTIFICATE blocks;
   [check_key] mirrors SSL_CTX_check_private_key. *)
let create_gen ~pem_error ~chain ~check_key ~cert_pem ~key_pem =
  if cert_pem = "" || key_pem = "" then Error pem_error
  else
    match pem_blocks ~label:"CERTIFICATE" cert_pem with
    | Error _ -> Error pem_error
    | Ok [] -> Error pem_error
    | Ok cert_ders -> (
        (* key: first block of the first label present, sci order *)
        let rec find_key = function
          | [] -> Error pem_error
          | label :: rest -> (
              match pem_blocks ~label key_pem with
              | Error _ -> Error pem_error
              | Ok [] -> find_key rest
              | Ok (der :: _) -> (
                  match parse_private_key label der with
                  | Some key -> Ok key
                  | None -> Error status_io))
        in
        match find_key [ "PRIVATE KEY"; "RSA PRIVATE KEY"; "EC PRIVATE KEY" ]
        with
        | Error _ as e -> e
        | Ok key -> (
            let chain_ders =
              if chain then cert_ders else [ List.hd cert_ders ]
            in
            let parsed = List.map parse_cert chain_ders in
            if List.exists (fun c -> c = None) parsed then
              Error status_io
            else begin
              let leaf = Option.get (List.hd parsed) in
              let matches = key_matches_cert key leaf in
              if check_key && not matches then Error status_io
              else
                Ok
                  { ctx_chain = chain_ders;
                    ctx_key = key;
                    ctx_key_matches = matches;
                    ctx_alpn_list = [];
                    ctx_min_version = 0;
                    ctx_max_version = 0;
                    ctx_require_client = false;
                    ctx_client_anchors = [] }
            end))

let create_memory ~cert_pem ~key_pem =
  create_gen ~pem_error:status_invalid ~chain:true ~check_key:true
    ~cert_pem ~key_pem

let read_whole_file path =
  try
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let buf = Bytes.create len in
    really_input ic buf 0 len;
    close_in ic;
    Some (Bytes.to_string buf)
  with _ -> None

let create_files ~cert_path ~key_path =
  if String.length cert_path >= 4096 || String.length key_path >= 4096
  then Error status_invalid
  else
    match (read_whole_file cert_path, read_whole_file key_path) with
    | Some cert_pem, Some key_pem ->
        create_gen ~pem_error:status_io ~chain:false ~check_key:false
          ~cert_pem ~key_pem
    | _ -> Error status_io

let ctx_set_alpn ctx csv =
  match parse_alpn_csv csv with
  | Error _ as e -> e
  | Ok protos ->
      ctx.ctx_alpn_list <- protos;
      Ok ()

let default_ca_paths =
  [ "/etc/ssl/certs/ca-certificates.crt";
    "/etc/pki/tls/certs/ca-bundle.crt";
    "/etc/ssl/cert.pem";
    "/etc/pki/tls/cert.pem" ]

let ctx_require_client_cert ctx ~ca_pem =
  let pem_result =
    match ca_pem with
    | Some pem -> Ok pem
    | None ->
        let rec try_paths = function
          | [] -> Error status_io
          | path :: rest -> (
              match read_whole_file path with
              | Some pem -> Ok pem
              | None -> try_paths rest)
        in
        try_paths default_ca_paths
  in
  match pem_result with
  | Error _ as e -> e
  | Ok pem -> (
      match pem_blocks ~label:"CERTIFICATE" pem with
      | Error _ -> Error status_io
      | Ok [] -> Error status_io
      | Ok ders ->
          let anchors = List.filter_map parse_cert ders in
          if anchors = [] then Error status_io
          else begin
            ctx.ctx_client_anchors <- anchors;
            ctx.ctx_require_client <- true;
            Ok ()
          end)

let ctx_set_version_bounds ctx ~min_version ~max_version =
  let valid v = v = 0 || v = 2 || v = 3 in
  (* sci applies min, then max; an invalid max leaves min applied *)
  if not (valid min_version) then Error status_invalid
  else begin
    ctx.ctx_min_version <- min_version;
    if not (valid max_version) then Error status_invalid
    else begin
      ctx.ctx_max_version <- max_version;
      Ok ()
    end
  end

(* ---- cipher suites / key schedule ---- *)

let cipher_name = function
  | 0x1301 -> "TLS_AES_128_GCM_SHA256"
  | 0x1302 -> "TLS_AES_256_GCM_SHA384"
  | 0x1303 -> "TLS_CHACHA20_POLY1305_SHA256"
  | _ -> "NONE"

let cipher_hash_code = function 0x1302 -> 1 | _ -> 0
let cipher_key_len = function 0x1302 | 0x1303 -> 32 | _ -> 16

(* Server preference 1301 > 1302 > 1303, mirroring the ASM accept
   scan order. *)
let negotiate_cipher offered =
  if List.mem 0x1301 offered then Some 0x1301
  else if List.mem 0x1302 offered then Some 0x1302
  else if List.mem 0x1303 offered then Some 0x1303
  else None

let hkdf_extract cipher salt ikm =
  let code = cipher_hash_code cipher in
  let salt =
    if salt = "" then String.make (hash_len_of_code code) '\000' else salt
  in
  hmac code salt ikm

let hkdf_expand cipher prk info len =
  let code = cipher_hash_code cipher in
  let buf = Buffer.create len in
  let prev = ref "" in
  let counter = ref 1 in
  while Buffer.length buf < len do
    prev :=
      hmac code prk (!prev ^ info ^ String.make 1 (Char.chr !counter));
    Buffer.add_string buf !prev;
    incr counter
  done;
  String.sub (Buffer.contents buf) 0 len

let hkdf_expand_label ~cipher ~secret ~label ~context ~len =
  let full_label = "tls13 " ^ label in
  let info =
    put_u16 len ^ vec8 full_label ^ vec8 context
  in
  hkdf_expand cipher secret info len

let derive_secret cipher secret label transcript_hash =
  hkdf_expand_label ~cipher ~secret ~label ~context:transcript_hash
    ~len:(hash_len_of_code (cipher_hash_code cipher))

type handshake_keys = {
  handshake_secret : string;
  client_hs_secret : string;
  server_hs_secret : string;
  client_hs_key : string;
  client_hs_iv : string;
  server_hs_key : string;
  server_hs_iv : string;
}

let traffic_key_iv cipher secret =
  ( hkdf_expand_label ~cipher ~secret ~label:"key" ~context:""
      ~len:(cipher_key_len cipher),
    hkdf_expand_label ~cipher ~secret ~label:"iv" ~context:"" ~len:12 )

let derive_handshake_keys ~cipher ~shared ~transcript_hash =
  let code = cipher_hash_code cipher in
  let hlen = hash_len_of_code code in
  let empty_hash = (hash_of_code code) "" in
  let early_secret =
    hkdf_extract cipher "" (String.make hlen '\000')
  in
  let derived = derive_secret cipher early_secret "derived" empty_hash in
  let handshake_secret = hkdf_extract cipher derived shared in
  let client_hs_secret =
    derive_secret cipher handshake_secret "c hs traffic" transcript_hash
  in
  let server_hs_secret =
    derive_secret cipher handshake_secret "s hs traffic" transcript_hash
  in
  let client_hs_key, client_hs_iv = traffic_key_iv cipher client_hs_secret in
  let server_hs_key, server_hs_iv = traffic_key_iv cipher server_hs_secret in
  { handshake_secret;
    client_hs_secret;
    server_hs_secret;
    client_hs_key;
    client_hs_iv;
    server_hs_key;
    server_hs_iv }

type application_keys = {
  client_app_secret : string;
  server_app_secret : string;
  client_app_key : string;
  client_app_iv : string;
  server_app_key : string;
  server_app_iv : string;
}

let derive_application_keys ~cipher ~handshake_secret ~transcript_hash =
  let code = cipher_hash_code cipher in
  let hlen = hash_len_of_code code in
  let empty_hash = (hash_of_code code) "" in
  let derived =
    derive_secret cipher handshake_secret "derived" empty_hash
  in
  let master_secret =
    hkdf_extract cipher derived (String.make hlen '\000')
  in
  let client_app_secret =
    derive_secret cipher master_secret "c ap traffic" transcript_hash
  in
  let server_app_secret =
    derive_secret cipher master_secret "s ap traffic" transcript_hash
  in
  let client_app_key, client_app_iv =
    traffic_key_iv cipher client_app_secret
  in
  let server_app_key, server_app_iv =
    traffic_key_iv cipher server_app_secret
  in
  { client_app_secret;
    server_app_secret;
    client_app_key;
    client_app_iv;
    server_app_key;
    server_app_iv }

let finished_verify_data ~cipher ~traffic_secret ~transcript_hash =
  let code = cipher_hash_code cipher in
  let finished_key =
    hkdf_expand_label ~cipher ~secret:traffic_secret ~label:"finished"
      ~context:"" ~len:(hash_len_of_code code)
  in
  hmac code finished_key transcript_hash

(* ---- ClientHello ---- *)

type client_hello = {
  legacy_version : int;
  random : string;
  session_id : string;
  ciphers : int list;
  supported_versions : int list;
  key_shares : (int * string) list;
  supported_groups : int list;
  sigalgs : int list;
  alpn : string list;
  has_sni : bool;
  raw : string;
}

exception Parse_fail

let parse_client_hello raw =
  try
    let n = String.length raw in
    if n < 4 || raw.[0] <> '\x01' then raise Parse_fail;
    let body_len = u24 raw 1 in
    if 4 + body_len <> n then raise Parse_fail;
    let pos = ref 4 in
    let need k = if !pos + k > n then raise Parse_fail in
    let take k =
      need k;
      let s = String.sub raw !pos k in
      pos := !pos + k;
      s
    in
    let take_u8 () =
      need 1;
      let v = u8 raw !pos in
      incr pos;
      v
    in
    let take_u16 () =
      need 2;
      let v = u16 raw !pos in
      pos := !pos + 2;
      v
    in
    let take_vec8 () =
      let len = take_u8 () in
      take len
    in
    let take_vec16 () =
      let len = take_u16 () in
      take len
    in
    let legacy_version = take_u16 () in
    let random = take 32 in
    let session_id = take_vec8 () in
    if String.length session_id > 32 then raise Parse_fail;
    let ciphers_bytes = take_vec16 () in
    if String.length ciphers_bytes < 2
       || String.length ciphers_bytes mod 2 <> 0
    then raise Parse_fail;
    let ciphers =
      List.init (String.length ciphers_bytes / 2) (fun i ->
          u16 ciphers_bytes (2 * i))
    in
    let compression = take_vec8 () in
    if not (String.contains compression '\000') then raise Parse_fail;
    let extensions =
      if !pos = n then []
      else begin
        let ext_bytes = take_vec16 () in
        if !pos <> n then raise Parse_fail;
        let epos = ref 0 in
        let en = String.length ext_bytes in
        let acc = ref [] in
        while !epos < en do
          if !epos + 4 > en then raise Parse_fail;
          let typ = u16 ext_bytes !epos in
          let len = u16 ext_bytes (!epos + 2) in
          if !epos + 4 + len > en then raise Parse_fail;
          if List.mem_assoc typ !acc then raise Parse_fail;
          acc := (typ, String.sub ext_bytes (!epos + 4) len) :: !acc;
          epos := !epos + 4 + len
        done;
        List.rev !acc
      end
    in
    let ext typ = List.assoc_opt typ extensions in
    let u16_list bytes =
      if String.length bytes mod 2 <> 0 then raise Parse_fail;
      List.init (String.length bytes / 2) (fun i -> u16 bytes (2 * i))
    in
    let supported_versions =
      match ext 43 with
      | None -> []
      | Some data ->
          if data = "" then raise Parse_fail;
          let len = u8 data 0 in
          if 1 + len <> String.length data then raise Parse_fail;
          u16_list (String.sub data 1 len)
    in
    let key_shares =
      match ext 51 with
      | None -> []
      | Some data ->
          if String.length data < 2 then raise Parse_fail;
          let len = u16 data 0 in
          if 2 + len <> String.length data then raise Parse_fail;
          let p = ref 2 in
          let acc = ref [] in
          while !p < String.length data do
            if !p + 4 > String.length data then raise Parse_fail;
            let group = u16 data !p in
            let klen = u16 data (!p + 2) in
            if !p + 4 + klen > String.length data then raise Parse_fail;
            acc :=
              (group, String.sub data (!p + 4) klen) :: !acc;
            p := !p + 4 + klen
          done;
          List.rev !acc
    in
    let supported_groups =
      match ext 10 with
      | None -> []
      | Some data ->
          if String.length data < 2 then raise Parse_fail;
          let len = u16 data 0 in
          if 2 + len <> String.length data then raise Parse_fail;
          u16_list (String.sub data 2 len)
    in
    let sigalgs =
      match ext 13 with
      | None -> []
      | Some data ->
          if String.length data < 2 then raise Parse_fail;
          let len = u16 data 0 in
          if 2 + len <> String.length data then raise Parse_fail;
          u16_list (String.sub data 2 len)
    in
    let alpn =
      match ext 16 with
      | None -> []
      | Some data ->
          if String.length data < 2 then raise Parse_fail;
          let len = u16 data 0 in
          if 2 + len <> String.length data then raise Parse_fail;
          let p = ref 2 in
          let acc = ref [] in
          while !p < String.length data do
            let plen = u8 data !p in
            if plen = 0 || !p + 1 + plen > String.length data then
              raise Parse_fail;
            acc := String.sub data (!p + 1) plen :: !acc;
            p := !p + 1 + plen
          done;
          List.rev !acc
    in
    Ok
      { legacy_version;
        random;
        session_id;
        ciphers;
        supported_versions;
        key_shares;
        supported_groups;
        sigalgs;
        alpn;
        has_sni = ext 0 <> None;
        raw }
  with Parse_fail -> Error status_io

let negotiate_sigalg ctx offered =
  let candidates =
    match ctx.ctx_key with
    | Rsa_key k when k.rsa_pss_key -> [ 0x0809; 0x080a; 0x080b ]
    | Rsa_key _ -> [ 0x0804; 0x0805; 0x0806 ]
    | Ec_key (curve, _, _) ->
        if curve.cname = "P-256" then [ 0x0403 ] else [ 0x0503 ]
    | Ed_key _ -> [ 0x0807 ]
  in
  List.find_opt (fun alg -> List.mem alg offered) candidates

(* ---- handshake message builders ---- *)

let extension typ data = put_u16 typ ^ vec16 data

let build_server_hello ~random ~session_id ~cipher ~key_share =
  let extensions =
    extension 43 "\x03\x04"
    ^ extension 51 (put_u16 0x001d ^ vec16 key_share)
  in
  let body =
    "\x03\x03" ^ random ^ vec8 session_id ^ put_u16 cipher ^ "\x00"
    ^ vec16 extensions
  in
  handshake_msg 2 body

(* HelloRetryRequest: ServerHello shape with the magic random and a
   key_share extension carrying only the selected group (x25519). *)
let hrr_random =
  "\xcf\x21\xad\x74\xe5\x9a\x61\x11\xbe\x1d\x8c\x02\x1e\x65\xb8\x91"
  ^ "\xc2\xa2\x11\x16\x7a\xbb\x8c\x5e\x07\x9e\x09\xe2\xc8\xa8\x33\x9c"

let build_hello_retry_request ~session_id ~cipher =
  let extensions =
    extension 43 "\x03\x04" ^ extension 51 (put_u16 0x001d)
  in
  let body =
    "\x03\x03" ^ hrr_random ^ vec8 session_id ^ put_u16 cipher ^ "\x00"
    ^ vec16 extensions
  in
  handshake_msg 2 body

let build_encrypted_extensions ~alpn ~ack_sni =
  let extensions =
    (if ack_sni then extension 0 "" else "")
    ^ (match alpn with
       | None -> ""
       | Some proto -> extension 16 (vec16 (vec8 proto)))
  in
  handshake_msg 8 (vec16 extensions)

let client_sigalgs_offered =
  [ 0x0804; 0x0805; 0x0806; 0x0809; 0x080a; 0x080b; 0x0403; 0x0503;
    0x0807 ]

let build_certificate_request () =
  let sigalgs =
    String.concat "" (List.map put_u16 client_sigalgs_offered)
  in
  let extensions = extension 13 (vec16 sigalgs) in
  handshake_msg 13 (vec8 "" ^ vec16 extensions)

let build_certificate chain =
  let entries =
    String.concat ""
      (List.map (fun der -> vec24 der ^ vec16 "") chain)
  in
  handshake_msg 11 (vec8 "" ^ vec24 entries)

let certificate_verify_content ~client ~transcript_hash =
  String.make 64 ' '
  ^ (if client then "TLS 1.3, client CertificateVerify"
     else "TLS 1.3, server CertificateVerify")
  ^ "\x00" ^ transcript_hash

let sign_with_key key sigalg content rng =
  match (key, sigalg) with
  | Rsa_key k, (0x0804 | 0x0809) -> rsa_pss_sign k 0 content rng
  | Rsa_key k, (0x0805 | 0x080a) -> rsa_pss_sign k 1 content rng
  | Rsa_key k, (0x0806 | 0x080b) -> rsa_pss_sign k 2 content rng
  | Ec_key (curve, d, _), 0x0403 when curve.cname = "P-256" ->
      ecdsa_sign curve d 0 content rng
  | Ec_key (curve, d, _), 0x0503 when curve.cname = "P-384" ->
      ecdsa_sign curve d 1 content rng
  | Ed_key (seed, _), 0x0807 -> Some (ed_sign seed content)
  | _ -> None

let build_certificate_verify_gen ~client ctx ~sigalg ~transcript_hash ~rng =
  if not ctx.ctx_key_matches then Error status_io
  else begin
    let content =
      certificate_verify_content ~client ~transcript_hash
    in
    match sign_with_key ctx.ctx_key sigalg content rng with
    | None -> Error status_io
    | Some signature ->
        Ok (handshake_msg 15 (put_u16 sigalg ^ vec16 signature))
  end

let build_certificate_verify ctx ~sigalg ~transcript_hash ~rng =
  build_certificate_verify_gen ~client:false ctx ~sigalg ~transcript_hash
    ~rng

let build_client_certificate_verify ctx ~sigalg ~transcript_hash ~rng =
  build_certificate_verify_gen ~client:true ctx ~sigalg ~transcript_hash
    ~rng

let build_client_certificate ~context chain =
  let entries =
    String.concat ""
      (List.map (fun der -> vec24 der ^ vec16 "") chain)
  in
  handshake_msg 11 (vec8 context ^ vec24 entries)

let build_finished verify_data = handshake_msg 20 verify_data

(* ---- sessions: handshake + record layer ---- *)

type transport = {
  recv_exact : int -> string;
  send_all : string -> unit;
}

type session = {
  s_transport : transport;
  s_cipher : int;
  s_alpn : string option;
  s_peer_chain : string list;
  s_verify_result : int;
  mutable s_dead : bool;
  mutable s_send_key : string;
  mutable s_send_iv : string;
  mutable s_send_seq : int64;
  mutable s_send_secret : string;
  mutable s_recv_key : string;
  mutable s_recv_iv : string;
  mutable s_recv_seq : int64;
  mutable s_recv_secret : string;
  mutable s_plain_buffer : string;
  mutable s_hs_leftover : string;
}

exception Accept_fail of int

let record_bytes typ payload =
  String.make 1 (Char.chr typ) ^ "\x03\x03" ^ vec16 payload

let nonce_of iv seq =
  let b = Bytes.of_string iv in
  for i = 0 to 7 do
    let byte =
      Int64.to_int
        (Int64.logand (Int64.shift_right_logical seq (8 * (7 - i))) 0xffL)
    in
    Bytes.set b (4 + i)
      (Char.chr (Char.code (Bytes.get b (4 + i)) lxor byte))
  done;
  Bytes.to_string b

let encrypt_record cipher key iv seq content_type plaintext =
  let inner = plaintext ^ String.make 1 (Char.chr content_type) in
  let header =
    "\x17\x03\x03" ^ put_u16 (String.length inner + 16)
  in
  let ct, tag =
    if cipher = 0x1303 then
      Chacha.aead_encrypt ~key ~nonce:(nonce_of iv seq) ~aad:header inner
    else aes_gcm_encrypt ~key ~nonce:(nonce_of iv seq) ~aad:header inner
  in
  header ^ ct ^ tag

let decrypt_record cipher key iv seq header payload =
  let plen = String.length payload in
  if plen < 17 then None
  else begin
    let ct = String.sub payload 0 (plen - 16) in
    let tag = String.sub payload (plen - 16) 16 in
    let decrypted =
      if cipher = 0x1303 then
        let plain, want =
          Chacha.aead_decrypt ~key ~nonce:(nonce_of iv seq) ~aad:header ct
        in
        if want = tag then Some plain else None
      else
        aes_gcm_decrypt ~key ~nonce:(nonce_of iv seq) ~aad:header
          ~ciphertext:ct ~tag
    in
    match decrypted with
    | None -> None
    | Some inner ->
        let rec strip i =
          if i < 0 then None
          else if inner.[i] = '\000' then strip (i - 1)
          else Some (Char.code inner.[i], String.sub inner 0 i)
        in
        strip (String.length inner - 1)
  end

let read_record transport =
  let header = transport.recv_exact 5 in
  let typ = u8 header 0 in
  let len = u16 header 3 in
  if len > 18432 then raise (Accept_fail status_io);
  let payload = if len = 0 then "" else transport.recv_exact len in
  (typ, header, payload)

(* split a handshake byte stream into complete messages + leftover *)
let split_handshake_messages data =
  let rec go pos acc =
    if pos + 4 > String.length data then
      (List.rev acc, String.sub data pos (String.length data - pos))
    else begin
      let len = u24 data (pos + 1) in
      if pos + 4 + len > String.length data then
        (List.rev acc, String.sub data pos (String.length data - pos))
      else
        go (pos + 4 + len)
          (String.sub data pos (4 + len) :: acc)
    end
  in
  go 0 []

let transcript_hash cipher msgs =
  (hash_of_code (cipher_hash_code cipher)) (String.concat "" msgs)

(* client chain verification; returns an X509_V_ERR_* code, 0 = ok *)
let verify_client_chain anchors ders =
  let certs = List.map parse_cert ders in
  if List.exists (fun c -> c = None) certs then 21
  else begin
    let certs = List.map Option.get certs in
    let now = Int64.of_float (Unix.time ()) in
    let validity_code =
      List.fold_left
        (fun acc cert ->
           if acc <> 0 then acc
           else if now < cert.cert_not_before then 9
           else if now > cert.cert_not_after then 10
           else 0)
        0 certs
    in
    if validity_code <> 0 then validity_code
    else begin
      (* path building: issuer among anchors or presented certs *)
      let eku_ok c =
        (not c.cert_ext_bad)
        && (match c.cert_eku with
            | None -> true
            | Some oids -> List.mem [2;5;29;37;0] oids || List.mem [1;3;6;1;5;5;7;3;2] oids)
      in
      let ca_code c below =
        if not (eku_ok c) then 26
        else if not c.cert_is_ca then 79
        else match c.cert_path_len with Some n when n < below -> 25 | _ -> 0
      in
      let rec build cert presented depth =
        if depth > 10 then 20
        else if
          List.exists (fun a -> a.cert_der = cert.cert_der) anchors
          && (depth = 0 || ca_code cert (depth - 1) = 0)
        then 0
        else begin
          let anchor_issuers =
            List.filter
              (fun a -> a.cert_subject = cert.cert_issuer)
              anchors
          in
          let presented_issuers =
            List.filter
              (fun c ->
                 c.cert_subject = cert.cert_issuer
                 && c.cert_der <> cert.cert_der)
              presented
          in
          let try_issuer issuer is_anchor =
            let cc = ca_code issuer depth in
            if cc <> 0 then Some cc
            else match public_key_of_cert issuer with
            | None -> Some 21
            | Some pub ->
                if
                  verify_x509_signature pub cert.cert_sig_alg
                    cert.cert_sig_params cert.cert_tbs cert.cert_sig
                then
                  if is_anchor then Some 0
                  else
                    Some
                      (build issuer
                         (List.filter
                            (fun c -> c.cert_der <> issuer.cert_der)
                            presented)
                         (depth + 1))
                else Some 21
          in
          let rec try_all = function
            | [] -> 20
            | (issuer, is_anchor) :: rest -> (
                match try_issuer issuer is_anchor with
                | Some 0 -> 0
                | Some code ->
                    let next = try_all rest in
                    if next = 0 then 0 else code
                | None -> try_all rest)
          in
          try_all
            (List.map (fun a -> (a, true)) anchor_issuers
            @ List.map (fun c -> (c, false)) presented_issuers)
        end
      in
      match certs with
      | [] -> 21
      | leaf :: rest -> if eku_ok leaf then build leaf rest 0 else 26
    end
  end

let accept_transport ctx transport ~rng =
  let send_plain_alert desc =
    try
      transport.send_all
        (record_bytes 21 (String.make 1 '\x02' ^ String.make 1 (Char.chr desc)))
    with _ -> ()
  in
  try
    (* ---- read ClientHello (plaintext handshake records) ---- *)
    let hs_buffer = ref "" in
    let read_client_hello_msg () =
      let rec loop () =
        let msgs, leftover = split_handshake_messages !hs_buffer in
        match msgs with
        | msg :: _ ->
            hs_buffer := leftover;
            msg
        | [] ->
            let typ, _header, payload = read_record transport in
            if typ = 22 then begin
              hs_buffer := !hs_buffer ^ payload;
              loop ()
            end else if typ = 20 then loop ()
            else raise (Accept_fail status_io)
      in
      loop ()
    in
    let parse_hello msg =
      match parse_client_hello msg with
      | Ok hello -> hello
      | Error code ->
          send_plain_alert 50 (* decode_error *);
          raise (Accept_fail code)
    in
    let hello1 = parse_hello (read_client_hello_msg ()) in
    (* version bounds: native stack speaks TLS 1.3 only *)
    if ctx.ctx_max_version = 2 then begin
      send_plain_alert 70 (* protocol_version *);
      raise (Accept_fail status_unsupported)
    end;
    if not (List.mem 0x0304 hello1.supported_versions) then begin
      send_plain_alert 70;
      raise (Accept_fail status_io)
    end;
    let cipher =
      match negotiate_cipher hello1.ciphers with
      | Some cipher -> cipher
      | None ->
          send_plain_alert 40 (* handshake_failure *);
          raise (Accept_fail status_io)
    in
    let x25519_share hello =
      match List.assoc_opt 0x001d hello.key_shares with
      | Some share when String.length share = 32 -> Some share
      | _ -> None
    in
    (* No x25519 share but the group is offered: HelloRetryRequest
       selecting x25519, then read ClientHello2.  Transcript becomes
       message_hash(CH1) || HRR || CH2 || SH ... (RFC 8446 4.4.1). *)
    let hello, transcript_prefix =
      match x25519_share hello1 with
      | Some _ -> (hello1, [])
      | None ->
          if not (List.mem 0x001d hello1.supported_groups) then begin
            send_plain_alert 40;
            raise (Accept_fail status_io)
          end;
          let hrr =
            build_hello_retry_request ~session_id:hello1.session_id
              ~cipher
          in
          transport.send_all (record_bytes 22 hrr);
          transport.send_all (record_bytes 20 "\x01");
          let hello2 = parse_hello (read_client_hello_msg ()) in
          if
            (not (List.mem 0x0304 hello2.supported_versions))
            || hello2.session_id <> hello1.session_id
            || negotiate_cipher hello2.ciphers <> Some cipher
            || x25519_share hello2 = None
          then begin
            send_plain_alert 40;
            raise (Accept_fail status_io)
          end;
          let synthetic =
            handshake_msg 254
              ((hash_of_code (cipher_hash_code cipher)) hello1.raw)
          in
          (hello2, [ synthetic; hrr ])
    in
    let client_share =
      match x25519_share hello with
      | Some share -> share
      | None ->
          send_plain_alert 40;
          raise (Accept_fail status_io)
    in
    let sigalg =
      match negotiate_sigalg ctx hello.sigalgs with
      | Some alg -> alg
      | None ->
          send_plain_alert 40;
          raise (Accept_fail status_io)
    in
    if not ctx.ctx_key_matches then begin
      send_plain_alert 80 (* internal_error *);
      raise (Accept_fail status_io)
    end;
    let alpn =
      select_alpn ~server:ctx.ctx_alpn_list ~client:hello.alpn
    in
    (* ---- ServerHello ---- *)
    let server_random = rng 32 in
    let eph_priv = rng 32 in
    let server_share =
      x25519 ~scalar:eph_priv ~u:("\x09" ^ String.make 31 '\000')
    in
    let shared = x25519 ~scalar:eph_priv ~u:client_share in
    if shared = String.make 32 '\000' then begin
      send_plain_alert 40;
      raise (Accept_fail status_io)
    end;
    let server_hello =
      build_server_hello ~random:server_random
        ~session_id:hello.session_id ~cipher ~key_share:server_share
    in
    transport.send_all (record_bytes 22 server_hello);
    transport.send_all (record_bytes 20 "\x01");
    let hs_keys =
      derive_handshake_keys ~cipher ~shared
        ~transcript_hash:
          (transcript_hash cipher
             (transcript_prefix @ [ hello.raw; server_hello ]))
    in
    (* ---- encrypted server flight ---- *)
    let ee =
      build_encrypted_extensions ~alpn ~ack_sni:hello.has_sni
    in
    let cert_req =
      if ctx.ctx_require_client then build_certificate_request () else ""
    in
    let cert_msg = build_certificate ctx.ctx_chain in
    let transcript_before_cv =
      transcript_prefix @ [ hello.raw; server_hello; ee ]
      @ (if cert_req = "" then [] else [ cert_req ])
      @ [ cert_msg ]
    in
    let cert_verify =
      match
        build_certificate_verify ctx ~sigalg
          ~transcript_hash:(transcript_hash cipher transcript_before_cv)
          ~rng
      with
      | Ok msg -> msg
      | Error code -> raise (Accept_fail code)
    in
    let server_finished =
      build_finished
        (finished_verify_data ~cipher
           ~traffic_secret:hs_keys.server_hs_secret
           ~transcript_hash:
             (transcript_hash cipher
                (transcript_before_cv @ [ cert_verify ])))
    in
    let server_flight =
      ee ^ cert_req ^ cert_msg ^ cert_verify ^ server_finished
    in
    let send_seq = ref 0L in
    let rec send_flight pos =
      if pos < String.length server_flight then begin
        let n = min 16384 (String.length server_flight - pos) in
        transport.send_all
          (encrypt_record cipher hs_keys.server_hs_key hs_keys.server_hs_iv
             !send_seq 22 (String.sub server_flight pos n));
        send_seq := Int64.succ !send_seq;
        send_flight (pos + n)
      end
    in
    send_flight 0;
    let app_keys =
      derive_application_keys ~cipher
        ~handshake_secret:hs_keys.handshake_secret
        ~transcript_hash:
          (transcript_hash cipher
             (transcript_before_cv @ [ cert_verify; server_finished ]))
    in
    let send_app_alert desc =
      try
        transport.send_all
          (encrypt_record cipher app_keys.server_app_key app_keys.server_app_iv
             0L 21 (String.make 1 '\x02' ^ String.make 1 (Char.chr desc)))
      with _ -> ()
    in
    (* ---- client flight ---- *)
    let recv_seq = ref 0L in
    let client_msgs = ref [] in
    let peer_chain = ref [] in
    let client_cert_msg = ref None in
    let client_cv = ref None in
    let finished_ok = ref false in
    let leftover = ref !hs_buffer in
    let process_client_msg msg =
      if String.length msg < 4 then raise (Accept_fail status_io);
      let typ = u8 msg 0 in
      let body = String.sub msg 4 (String.length msg - 4) in
      match typ with
      | 11 ->
          (* Certificate *)
          if String.length body < 1 then raise (Accept_fail status_io);
          let ctx_len = u8 body 0 in
          if 1 + ctx_len + 3 > String.length body then
            raise (Accept_fail status_io);
          let entries_len = u24 body (1 + ctx_len) in
          let start = 1 + ctx_len + 3 in
          if start + entries_len <> String.length body then
            raise (Accept_fail status_io);
          let pos = ref start in
          let ders = ref [] in
          while !pos < String.length body do
            if !pos + 3 > String.length body then
              raise (Accept_fail status_io);
            let dlen = u24 body !pos in
            if !pos + 3 + dlen + 2 > String.length body then
              raise (Accept_fail status_io);
            let der = String.sub body (!pos + 3) dlen in
            let ext_len = u16 body (!pos + 3 + dlen) in
            if !pos + 3 + dlen + 2 + ext_len > String.length body then
              raise (Accept_fail status_io);
            ders := der :: !ders;
            pos := !pos + 3 + dlen + 2 + ext_len
          done;
          peer_chain := List.rev !ders;
          client_cert_msg := Some msg;
          client_msgs := msg :: !client_msgs
      | 15 ->
          if String.length body < 4 then raise (Accept_fail status_io);
          let alg = u16 body 0 in
          let slen = u16 body 2 in
          if 4 + slen <> String.length body then
            raise (Accept_fail status_io);
          client_cv := Some (alg, String.sub body 4 slen);
          client_msgs := msg :: !client_msgs
      | 20 ->
          let transcript =
            transcript_before_cv @ [ cert_verify; server_finished ]
            @ List.rev !client_msgs
          in
          let expected =
            finished_verify_data ~cipher
              ~traffic_secret:hs_keys.client_hs_secret
              ~transcript_hash:(transcript_hash cipher transcript)
          in
          if body <> expected then begin
            send_app_alert 51 (* decrypt_error *);
            raise (Accept_fail status_io)
          end;
          finished_ok := true
      | _ -> raise (Accept_fail status_io)
    in
    while not !finished_ok do
      let msgs, rest = split_handshake_messages !leftover in
      leftover := rest;
      List.iter process_client_msg msgs;
      if not !finished_ok then begin
        let typ, header, payload = read_record transport in
        if typ = 20 then ()
        else if typ = 23 then begin
          match
            decrypt_record cipher hs_keys.client_hs_key hs_keys.client_hs_iv
              !recv_seq header payload
          with
          | Some (22, plaintext) ->
              recv_seq := Int64.succ !recv_seq;
              leftover := !leftover ^ plaintext
          | Some (21, _) -> raise (Accept_fail status_io)
          | _ ->
              send_app_alert 51;
              raise (Accept_fail status_io)
        end else raise (Accept_fail status_io)
      end
    done;
    (* ---- client certificate gate (mutual TLS) ---- *)
    let verify_result = ref 0 in
    if ctx.ctx_require_client then begin
      if !peer_chain = [] then begin
        send_app_alert 116 (* certificate_required *);
        raise (Accept_fail status_tls_verify)
      end;
      let code =
        verify_client_chain ctx.ctx_client_anchors !peer_chain
      in
      verify_result := code;
      if code <> 0 then begin
        send_app_alert (if code = 20 then 48 else 42);
        raise (Accept_fail status_tls_verify)
      end;
      (* CertificateVerify signature *)
      let cv_ok =
        match (!client_cv, !client_cert_msg) with
        | Some (alg, signature), Some _cert_msg
          when List.mem alg client_sigalgs_offered -> (
            match parse_cert (List.hd !peer_chain) with
            | None -> false
            | Some leaf -> (
                match public_key_of_cert leaf with
                | None -> false
                | Some pub ->
                    let transcript =
                      transcript_before_cv
                      @ [ cert_verify; server_finished ]
                      @ (match !client_cert_msg with
                         | Some m -> [ m ]
                         | None -> [])
                    in
                    let content =
                      certificate_verify_content ~client:true
                        ~transcript_hash:
                          (transcript_hash cipher transcript)
                    in
                    (match (pub, alg) with
                     | Rsa_pub (n, e, false), 0x0804 ->
                         rsa_pss_verify n e 0 content signature
                     | Rsa_pub (n, e, false), 0x0805 ->
                         rsa_pss_verify n e 1 content signature
                     | Rsa_pub (n, e, false), 0x0806 ->
                         rsa_pss_verify n e 2 content signature
                     | Rsa_pub (n, e, true), 0x0809 ->
                         rsa_pss_verify n e 0 content signature
                     | Rsa_pub (n, e, true), 0x080a ->
                         rsa_pss_verify n e 1 content signature
                     | Rsa_pub (n, e, true), 0x080b ->
                         rsa_pss_verify n e 2 content signature
                     | Ec_pub (curve, point), 0x0403
                       when curve.cname = "P-256" ->
                         ecdsa_verify curve point 0 content signature
                     | Ec_pub (curve, point), 0x0503
                       when curve.cname = "P-384" ->
                         ecdsa_verify curve point 1 content signature
                     | Ed_pub pub_bytes, 0x0807 ->
                         ed_verify pub_bytes content signature
                     | _ -> false)))
        | _ -> false
      in
      if not cv_ok then begin
        send_app_alert 51;
        raise (Accept_fail status_io)
      end
    end;
    Ok
      { s_transport = transport;
        s_cipher = cipher;
        s_alpn = alpn;
        s_peer_chain = !peer_chain;
        s_verify_result = !verify_result;
        s_dead = false;
        s_send_key = app_keys.server_app_key;
        s_send_iv = app_keys.server_app_iv;
        s_send_seq = 0L;
        s_send_secret = app_keys.server_app_secret;
        s_recv_key = app_keys.client_app_key;
        s_recv_iv = app_keys.client_app_iv;
        s_recv_seq = 0L;
        s_recv_secret = app_keys.client_app_secret;
        s_plain_buffer = "";
        s_hs_leftover = !leftover }
  with
  | Accept_fail code -> Error code
  | End_of_file -> Error status_io
  | Unix.Unix_error _ -> Error status_io
  | _ -> Error status_io

let accept_fd ctx fd ~rng =
  let transport =
    { recv_exact =
        (fun n ->
           let buf = Bytes.create n in
           let rec go pos =
             if pos >= n then Bytes.to_string buf
             else begin
               let r = Unix.read fd buf pos (n - pos) in
               if r <= 0 then raise End_of_file;
               go (pos + r)
             end
           in
           go 0);
      send_all =
        (fun s ->
           let buf = Bytes.of_string s in
           let rec go pos =
             if pos < Bytes.length buf then begin
               let w = Unix.write fd buf pos (Bytes.length buf - pos) in
               if w <= 0 then raise (Unix.Unix_error (Unix.EIO, "write", ""));
               go (pos + w)
             end
           in
           go 0) }
  in
  accept_transport ctx transport ~rng

let update_traffic_secret session ~send =
  let secret =
    hkdf_expand_label ~cipher:session.s_cipher
      ~secret:(if send then session.s_send_secret else session.s_recv_secret)
      ~label:"traffic upd" ~context:""
      ~len:(hash_len_of_code (cipher_hash_code session.s_cipher))
  in
  let key, iv = traffic_key_iv session.s_cipher secret in
  if send then begin
    session.s_send_secret <- secret;
    session.s_send_key <- key;
    session.s_send_iv <- iv;
    session.s_send_seq <- 0L
  end else begin
    session.s_recv_secret <- secret;
    session.s_recv_key <- key;
    session.s_recv_iv <- iv;
    session.s_recv_seq <- 0L
  end

let read session ~cap =
  if cap <= 0 || session.s_dead then Error status_io
  else begin
    let take_buffered () =
      let n = min cap (String.length session.s_plain_buffer) in
      let out = String.sub session.s_plain_buffer 0 n in
      session.s_plain_buffer <-
        String.sub session.s_plain_buffer n
          (String.length session.s_plain_buffer - n);
      Ok out
    in
    if session.s_plain_buffer <> "" then take_buffered ()
    else begin
      let rec loop () =
        let typ, header, payload = read_record session.s_transport in
        if typ = 20 then loop ()
        else if typ <> 23 then begin
          session.s_dead <- true;
          Error status_io
        end else
          match
            decrypt_record session.s_cipher session.s_recv_key session.s_recv_iv
              session.s_recv_seq header payload
          with
          | None ->
              session.s_dead <- true;
              Error status_io
          | Some (23, plaintext) ->
              session.s_recv_seq <- Int64.succ session.s_recv_seq;
              if plaintext = "" then loop ()
              else begin
                session.s_plain_buffer <- plaintext;
                take_buffered ()
              end
          | Some (22, plaintext) ->
              session.s_recv_seq <- Int64.succ session.s_recv_seq;
              let msgs, rest =
                split_handshake_messages
                  (session.s_hs_leftover ^ plaintext)
              in
              session.s_hs_leftover <- rest;
              List.iter
                (fun msg ->
                   if String.length msg >= 5 && u8 msg 0 = 24 then begin
                     (* KeyUpdate *)
                     let requested = u8 msg 4 = 1 in
                     update_traffic_secret session ~send:false;
                     if requested then begin
                       let ku = handshake_msg 24 "\x00" in
                       (try
                          session.s_transport.send_all
                            (encrypt_record session.s_cipher session.s_send_key
                               session.s_send_iv session.s_send_seq 22 ku);
                          session.s_send_seq <-
                            Int64.succ session.s_send_seq
                        with _ -> ());
                       update_traffic_secret session ~send:true
                     end
                   end)
                msgs;
              loop ()
          | Some _ ->
              (* alert (incl. close_notify) or unexpected type *)
              session.s_dead <- true;
              Error status_io
      in
      try loop ()
      with _ ->
        session.s_dead <- true;
        Error status_io
    end
  end

let write session data =
  if data = "" || session.s_dead then Error status_io
  else begin
    try
      let rec go pos =
        if pos < String.length data then begin
          let n = min 16384 (String.length data - pos) in
          session.s_transport.send_all
            (encrypt_record session.s_cipher session.s_send_key session.s_send_iv
               session.s_send_seq 23 (String.sub data pos n));
          session.s_send_seq <- Int64.succ session.s_send_seq;
          go (pos + n)
        end
      in
      go 0;
      Ok (String.length data)
    with _ ->
      session.s_dead <- true;
      Error status_io
  end

let close session =
  if not session.s_dead then begin
    (try
       session.s_transport.send_all
         (encrypt_record session.s_cipher session.s_send_key session.s_send_iv
            session.s_send_seq 21 "\x01\x00")
     with _ -> ());
    session.s_dead <- true
  end;
  status_ok

let negotiated_json session =
  negotiated_json_of ~version:"TLSv1.3"
    ~cipher:(cipher_name session.s_cipher)
    ~alpn:(Option.value session.s_alpn ~default:"")

let peer_cert_chain_json session =
  peer_cert_chain_json_of_ders session.s_peer_chain

let session_verify_result session = session.s_verify_result

(* ---- DTLS 1.2 server reuse (lib/dtls.ml session layer) ---- *)

let ctx_chain_ders ctx = ctx.ctx_chain

let ctx_key_matches ctx = ctx.ctx_key_matches

let ctx_key_kind ctx =
  match ctx.ctx_key with
  | Rsa_key k -> if k.rsa_pss_key then `Rsa_pss else `Rsa
  | Ec_key (curve, _, _) ->
      if curve.cname = "P-256" then `Ec256 else `Ec384
  | Ed_key _ -> `Ed25519

(* TLS 1.2 SignatureAndHashAlgorithm signing for ServerKeyExchange:
   0x0401/0x0501/0x0601 RSA PKCS#1 v1.5 SHA-256/384/512,
   0x0809/0x080a/0x080b RSA-PSS SHA-256/384/512 (PSS key only),
   0x0403 ECDSA P-256 SHA-256, 0x0503 ECDSA P-384 SHA-384,
   0x0807 Ed25519. *)
let ctx_sign_tls12 ctx ~sigalg msg ~rng =
  match (ctx.ctx_key, sigalg) with
  | Rsa_key k, 0x0401 when not k.rsa_pss_key -> rsa_pkcs1_sign k 0 msg
  | Rsa_key k, 0x0501 when not k.rsa_pss_key -> rsa_pkcs1_sign k 1 msg
  | Rsa_key k, 0x0601 when not k.rsa_pss_key -> rsa_pkcs1_sign k 2 msg
  | Rsa_key k, 0x0809 when k.rsa_pss_key -> rsa_pss_sign k 0 msg rng
  | Rsa_key k, 0x080a when k.rsa_pss_key -> rsa_pss_sign k 1 msg rng
  | Rsa_key k, 0x080b when k.rsa_pss_key -> rsa_pss_sign k 2 msg rng
  | Ec_key (curve, d, _), 0x0403 when curve.cname = "P-256" ->
      ecdsa_sign curve d 0 msg rng
  | Ec_key (curve, d, _), 0x0503 when curve.cname = "P-384" ->
      ecdsa_sign curve d 1 msg rng
  | Ed_key (seed, _), 0x0807 -> Some (ed_sign seed msg)
  | _ -> None

let ecdhe_p256_keypair ~rng =
  let c = Lazy.force curve_p256 in
  let rec attempt tries =
    if tries <= 0 then None
    else
      let d_bytes = rng 32 in
      let d = bn_of_bytes_be d_bytes c.cn.ml in
      if bn_is_zero d || bn_cmp d c.cn.mn >= 0 then attempt (tries - 1)
      else
        match ec_pub_of_priv c d_bytes with
        | None -> attempt (tries - 1)
        | Some pub -> Some (d_bytes, pub)
  in
  attempt 100

let ecdhe_p256_shared ~priv peer_pub =
  let c = Lazy.force curve_p256 in
  match ec_parse_pub c peer_pub with
  | None -> None
  | Some q -> (
      let d = bn_of_bytes_be priv c.cn.ml in
      if bn_is_zero d || bn_cmp d c.cn.mn >= 0 then None
      else
        match ec_to_affine c (ec_mul c d q) with
        | None -> None
        | Some (x, _) -> Some (bn_to_bytes_be x 32))
