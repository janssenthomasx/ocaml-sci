(* ML-KEM-768 (FIPS 203) pure OCaml.  See mlkem.mli.
   Parameters: k=3, eta1=eta2=2, du=10, dv=4, q=3329, n=256. *)

(* ---- Keccak-f[1600] ---- *)

let keccak_rc =
  [| 0x0000000000000001L; 0x0000000000008082L; 0x800000000000808aL;
     0x8000000080008000L; 0x000000000000808bL; 0x0000000080000001L;
     0x8000000080008081L; 0x8000000000008009L; 0x000000000000008aL;
     0x0000000000000088L; 0x0000000080008009L; 0x000000008000000aL;
     0x000000008000808bL; 0x800000000000008bL; 0x8000000000008089L;
     0x8000000000008003L; 0x8000000000008002L; 0x8000000000000080L;
     0x000000000000800aL; 0x800000008000000aL; 0x8000000080008081L;
     0x8000000000008080L; 0x0000000080000001L; 0x8000000080008008L |]

(* rotation offsets r[x][y], lane index x + 5*y *)
let keccak_rot =
  [| 0; 1; 62; 28; 27;
     36; 44; 6; 55; 20;
     3; 10; 43; 25; 39;
     41; 45; 15; 21; 8;
     18; 2; 61; 56; 14 |]

(* pi: destination lane of lane (x,y) is (y, (2x+3y) mod 5) *)
let keccak_pi =
  Array.init 25 (fun i ->
      let x = i mod 5 and y = i / 5 in
      y + (5 * ((2 * x + 3 * y) mod 5)))

let rotl64 v n =
  if n = 0 then v
  else Int64.(logor (shift_left v n) (shift_right_logical v (64 - n)))

let keccak_f1600 (st : int64 array) =
  let c = Array.make 5 0L and d = Array.make 5 0L in
  let b = Array.make 25 0L in
  for round = 0 to 23 do
    for x = 0 to 4 do
      c.(x) <-
        Int64.(
          logxor st.(x)
            (logxor st.(x + 5)
               (logxor st.(x + 10) (logxor st.(x + 15) st.(x + 20)))))
    done;
    for x = 0 to 4 do
      d.(x) <- Int64.logxor c.((x + 4) mod 5) (rotl64 c.((x + 1) mod 5) 1)
    done;
    for i = 0 to 24 do
      st.(i) <- Int64.logxor st.(i) d.(i mod 5)
    done;
    for i = 0 to 24 do
      b.(keccak_pi.(i)) <- rotl64 st.(i) keccak_rot.(i)
    done;
    for y = 0 to 4 do
      for x = 0 to 4 do
        st.(x + (5 * y)) <-
          Int64.(
            logxor b.(x + (5 * y))
              (logand
                 (lognot b.(((x + 1) mod 5) + (5 * y)))
                 b.(((x + 2) mod 5) + (5 * y))))
      done
    done;
    st.(0) <- Int64.logxor st.(0) keccak_rc.(round)
  done

(* Sponge with byte suffix (SHA3: 0x06, SHAKE: 0x1f), pad10*1. *)
let sponge ~rate ~suffix (input : string) (out_len : int) : string =
  let st = Array.make 25 0L in
  let absorb_block off len =
    for i = 0 to len - 1 do
      let lane = i / 8 and sh = 8 * (i mod 8) in
      st.(lane) <-
        Int64.(
          logxor st.(lane)
            (shift_left (of_int (Char.code input.[off + i])) sh))
    done
  in
  let n = String.length input in
  let pos = ref 0 in
  while n - !pos >= rate do
    absorb_block !pos rate;
    keccak_f1600 st;
    pos := !pos + rate
  done;
  (* final block: remaining bytes + suffix + top bit *)
  let rem = n - !pos in
  absorb_block !pos rem;
  let lane = rem / 8 and sh = 8 * (rem mod 8) in
  st.(lane) <-
    Int64.(logxor st.(lane) (shift_left (of_int suffix) sh));
  let last = rate - 1 in
  st.(last / 8) <-
    Int64.(
      logxor st.(last / 8)
        (shift_left 0x80L (8 * (last mod 8))));
  keccak_f1600 st;
  let out = Bytes.make out_len '\000' in
  let produced = ref 0 in
  while !produced < out_len do
    let take = min rate (out_len - !produced) in
    for i = 0 to take - 1 do
      let lane = i / 8 and sh = 8 * (i mod 8) in
      Bytes.set out (!produced + i)
        (Char.chr
           Int64.(to_int (logand (shift_right_logical st.(lane) sh) 0xffL)))
    done;
    produced := !produced + take;
    if !produced < out_len then keccak_f1600 st
  done;
  Bytes.to_string out

let sha3_256 s = sponge ~rate:136 ~suffix:0x06 s 32
let sha3_512 s = sponge ~rate:72 ~suffix:0x06 s 64
let shake128 s len = sponge ~rate:168 ~suffix:0x1f s len
let shake256 s len = sponge ~rate:136 ~suffix:0x1f s len

(* ---- ML-KEM-768 core ---- *)

let q = 3329
let k = 3
let ek_len = 1184
let dk_len = 2400
let ct_len = 1088

type poly = int array (* 256 coeffs mod q *)

let poly_zero () : poly = Array.make 256 0

let modq x =
  let r = x mod q in
  if r < 0 then r + q else r

let bit_rev7 i =
  let r = ref 0 in
  for b = 0 to 6 do
    if i land (1 lsl b) <> 0 then r := !r lor (1 lsl (6 - b))
  done;
  !r

(* zeta powers: 17^(bitrev7(i)) *)
let zeta_pow i =
  let e = bit_rev7 i in
  let acc = ref 1 in
  for _ = 1 to e do
    acc := (!acc * 17) mod q
  done;
  !acc

let ntt (f : poly) : poly =
  let f = Array.copy f in
  let len = ref 128 and kk = ref 1 in
  while !len >= 2 do
    let start = ref 0 in
    while !start < 256 do
      let zeta = zeta_pow !kk in
      incr kk;
      for j = !start to !start + !len - 1 do
        let t = (zeta * f.(j + !len)) mod q in
        f.(j + !len) <- modq (f.(j) - t);
        f.(j) <- modq (f.(j) + t)
      done;
      start := !start + (2 * !len)
    done;
    len := !len / 2
  done;
  f

let ntt_inv (f : poly) : poly =
  let f = Array.copy f in
  let len = ref 2 and kk = ref 127 in
  while !len <= 128 do
    let start = ref 0 in
    while !start < 256 do
      let zeta = zeta_pow !kk in
      decr kk;
      for j = !start to !start + !len - 1 do
        let t = f.(j) in
        f.(j) <- modq (t + f.(j + !len));
        f.(j + !len) <- (zeta * modq (f.(j + !len) - t)) mod q
      done;
      start := !start + (2 * !len)
    done;
    len := !len * 2
  done;
  Array.map (fun x -> (x * 3303) mod q) f

let mul_ntt (a : poly) (b : poly) : poly =
  let c = poly_zero () in
  for i = 0 to 127 do
    let gamma =
      let e = (2 * bit_rev7 i) + 1 in
      let acc = ref 1 in
      for _ = 1 to e do
        acc := (!acc * 17) mod q
      done;
      !acc
    in
    let a0 = a.(2 * i) and a1 = a.((2 * i) + 1) in
    let b0 = b.(2 * i) and b1 = b.((2 * i) + 1) in
    c.(2 * i) <- (a0 * b0 + (a1 * b1 mod q * gamma)) mod q;
    c.((2 * i) + 1) <- (a0 * b1 + (a1 * b0)) mod q
  done;
  c

let poly_add a b = Array.map2 (fun x y -> modq (x + y)) a b
let poly_sub a b = Array.map2 (fun x y -> modq (x - y)) a b

(* SampleNTT: SHAKE128(rho || b1 || b2), rejection sample. *)
let sample_ntt rho b1 b2 : poly =
  let seed = rho ^ String.make 1 (Char.chr b1) ^ String.make 1 (Char.chr b2) in
  (* 3 bytes per candidate; 840 bytes is far beyond the expected
     ~1.03x256 candidates (accept prob 3329/4096 per candidate);
     regenerate with a longer squeeze if ever short, keeping the
     stream prefix identical (SHAKE prefix property). *)
  let rec go out_len =
    let stream = shake128 seed out_len in
    let f = poly_zero () in
    let j = ref 0 and pos = ref 0 in
    while !j < 256 && !pos + 3 <= out_len do
      let b0 = Char.code stream.[!pos] in
      let b1' = Char.code stream.[!pos + 1] in
      let b2' = Char.code stream.[!pos + 2] in
      pos := !pos + 3;
      let d1 = b0 + (256 * (b1' mod 16)) in
      let d2 = (b1' / 16) + (16 * b2') in
      if d1 < q && !j < 256 then begin
        f.(!j) <- d1;
        incr j
      end;
      if d2 < q && !j < 256 then begin
        f.(!j) <- d2;
        incr j
      end
    done;
    if !j = 256 then f else go (out_len * 2)
  in
  go 1024

(* SamplePolyCBD eta=2: PRF = SHAKE256(seed || nonce, 128). *)
let sample_cbd seed nonce : poly =
  let stream = shake256 (seed ^ String.make 1 (Char.chr nonce)) 128 in
  let bit i =
    (Char.code stream.[i / 8] lsr (i mod 8)) land 1
  in
  Array.init 256 (fun i ->
      let x = bit (4 * i) + bit ((4 * i) + 1) in
      let y = bit ((4 * i) + 2) + bit ((4 * i) + 3) in
      modq (x - y))

let compress d x =
  let pow2d = 1 lsl d in
  ((x * pow2d * 2 + q) / (2 * q)) mod pow2d

let decompress d y =
  let pow2d = 1 lsl d in
  (y * q + (pow2d / 2)) / pow2d

(* ByteEncode_d / ByteDecode_d, d in {1,4,10,12}. *)
let byte_encode d (f : poly) : string =
  let out = Bytes.make (32 * d) '\000' in
  let bitpos = ref 0 in
  for i = 0 to 255 do
    let v = if d = 12 then f.(i) mod q else f.(i) mod (1 lsl d) in
    for b = 0 to d - 1 do
      if v land (1 lsl b) <> 0 then begin
        let p = !bitpos + b in
        Bytes.set out (p / 8)
          (Char.chr (Char.code (Bytes.get out (p / 8)) lor (1 lsl (p mod 8))))
      end
    done;
    bitpos := !bitpos + d
  done;
  Bytes.to_string out

let byte_decode d (s : string) (off : int) : poly =
  Array.init 256 (fun i ->
      let v = ref 0 in
      for b = 0 to d - 1 do
        let p = (i * d) + b in
        let bit = (Char.code s.[off + (p / 8)] lsr (p mod 8)) land 1 in
        v := !v lor (bit lsl b)
      done;
      if d = 12 then !v mod q else !v)

let encode_vec12 (v : poly array) =
  String.concat "" (Array.to_list (Array.map (byte_encode 12) v))

let decode_vec12 s off =
  Array.init k (fun i -> byte_decode 12 s (off + (384 * i)))

let matrix_a rho =
  Array.init k (fun i -> Array.init k (fun j -> sample_ntt rho j i))

(* K-PKE.KeyGen from (rho, sigma) *)
let kpke_keygen rho sigma =
  let a = matrix_a rho in
  let s = Array.init k (fun i -> sample_cbd sigma i) in
  let e = Array.init k (fun i -> sample_cbd sigma (k + i)) in
  let s_hat = Array.map ntt s in
  let e_hat = Array.map ntt e in
  let t_hat =
    Array.init k (fun i ->
        let acc = ref e_hat.(i) in
        for j = 0 to k - 1 do
          acc := poly_add !acc (mul_ntt a.(i).(j) s_hat.(j))
        done;
        !acc)
  in
  (encode_vec12 t_hat ^ rho, encode_vec12 s_hat)

let kpke_encrypt ek m coins =
  let t_hat = decode_vec12 ek 0 in
  let rho = String.sub ek (384 * k) 32 in
  let a = matrix_a rho in
  let r = Array.init k (fun i -> sample_cbd coins i) in
  let e1 = Array.init k (fun i -> sample_cbd coins (k + i)) in
  let e2 = sample_cbd coins (2 * k) in
  let r_hat = Array.map ntt r in
  let u =
    Array.init k (fun i ->
        let acc = ref (poly_zero ()) in
        for j = 0 to k - 1 do
          acc := poly_add !acc (mul_ntt a.(j).(i) r_hat.(j))
        done;
        poly_add (ntt_inv !acc) e1.(i))
  in
  let mu =
    Array.map (decompress 1) (byte_decode 1 m 0)
  in
  let v =
    let acc = ref (poly_zero ()) in
    for j = 0 to k - 1 do
      acc := poly_add !acc (mul_ntt t_hat.(j) r_hat.(j))
    done;
    poly_add (poly_add (ntt_inv !acc) e2) mu
  in
  let c1 =
    String.concat ""
      (Array.to_list
         (Array.map (fun p -> byte_encode 10 (Array.map (compress 10) p)) u))
  in
  let c2 = byte_encode 4 (Array.map (compress 4) v) in
  c1 ^ c2

let kpke_decrypt dk_pke ct =
  let u =
    Array.init k (fun i ->
        Array.map (decompress 10) (byte_decode 10 ct (320 * i)))
  in
  let v = Array.map (decompress 4) (byte_decode 4 ct (320 * k)) in
  let s_hat = decode_vec12 dk_pke 0 in
  let acc = ref (poly_zero ()) in
  for j = 0 to k - 1 do
    acc := poly_add !acc (mul_ntt s_hat.(j) (ntt u.(j)))
  done;
  let w = poly_sub v (ntt_inv !acc) in
  byte_encode 1 (Array.map (compress 1) w)

let keygen ~d ~z =
  if String.length d <> 32 || String.length z <> 32 then
    invalid_arg "Mlkem.keygen: seeds must be 32 bytes";
  let g = sha3_512 (d ^ String.make 1 (Char.chr k)) in
  let rho = String.sub g 0 32 and sigma = String.sub g 32 32 in
  let ek, dk_pke = kpke_keygen rho sigma in
  let dk = dk_pke ^ ek ^ sha3_256 ek ^ z in
  (ek, dk)

let encaps ~ek ~m =
  if String.length ek <> ek_len || String.length m <> 32 then
    invalid_arg "Mlkem.encaps: bad input length";
  (* FIPS 203 section 7.1 modulus check: the t-hat coefficients in
     ek[0..1152) must all be < q (byte_decode 12 would otherwise
     silently fold non-canonical coefficients). *)
  if encode_vec12 (decode_vec12 ek 0) <> String.sub ek 0 (384 * k) then
    invalid_arg "Mlkem.encaps: ek modulus check failed";
  let g = sha3_512 (m ^ sha3_256 ek) in
  let shared = String.sub g 0 32 and coins = String.sub g 32 32 in
  (shared, kpke_encrypt ek m coins)

let decaps ~dk ~ct =
  if String.length dk <> dk_len || String.length ct <> ct_len then
    invalid_arg "Mlkem.decaps: bad input length";
  let dk_pke = String.sub dk 0 (384 * k) in
  let ek = String.sub dk (384 * k) ek_len in
  let h = String.sub dk ((384 * k) + ek_len) 32 in
  let z = String.sub dk ((384 * k) + ek_len + 32) 32 in
  (* FIPS 203 section 7.2 hash check: stored h must equal H(ek). *)
  if sha3_256 ek <> h then
    invalid_arg "Mlkem.decaps: dk hash check failed";
  let m' = kpke_decrypt dk_pke ct in
  let g = sha3_512 (m' ^ h) in
  let shared' = String.sub g 0 32 and coins' = String.sub g 32 32 in
  let kbar = shake256 (z ^ ct) 32 in
  let ct' = kpke_encrypt ek m' coins' in
  if ct' = ct then shared' else kbar
