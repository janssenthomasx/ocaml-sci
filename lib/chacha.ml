(* ChaCha20-Poly1305 AEAD (RFC 8439), pure OCaml. *)

let load32 s off =
  let b i = Int32.of_int (Char.code s.[off + i]) in
  Int32.logor (b 0)
    (Int32.logor (Int32.shift_left (b 1) 8)
       (Int32.logor (Int32.shift_left (b 2) 16)
          (Int32.shift_left (b 3) 24)))

let store32 buf off v =
  for i = 0 to 3 do
    Bytes.set buf (off + i)
      (Char.chr
         (Int32.to_int
            (Int32.logand (Int32.shift_right_logical v (8 * i)) 0xffl)))
  done

let rotl v n =
  Int32.logor (Int32.shift_left v n) (Int32.shift_right_logical v (32 - n))

let quarter_round st a b c d =
  st.(a) <- Int32.add st.(a) st.(b);
  st.(d) <- rotl (Int32.logxor st.(d) st.(a)) 16;
  st.(c) <- Int32.add st.(c) st.(d);
  st.(b) <- rotl (Int32.logxor st.(b) st.(c)) 12;
  st.(a) <- Int32.add st.(a) st.(b);
  st.(d) <- rotl (Int32.logxor st.(d) st.(a)) 8;
  st.(c) <- Int32.add st.(c) st.(d);
  st.(b) <- rotl (Int32.logxor st.(b) st.(c)) 7

let chacha_block ~key ~nonce counter =
  let st = Array.make 16 0l in
  st.(0) <- 0x61707865l;
  st.(1) <- 0x3320646el;
  st.(2) <- 0x79622d32l;
  st.(3) <- 0x6b206574l;
  for i = 0 to 7 do
    st.(4 + i) <- load32 key (4 * i)
  done;
  st.(12) <- Int32.of_int counter;
  for i = 0 to 2 do
    st.(13 + i) <- load32 nonce (4 * i)
  done;
  let orig = Array.copy st in
  for _ = 1 to 10 do
    quarter_round st 0 4 8 12;
    quarter_round st 1 5 9 13;
    quarter_round st 2 6 10 14;
    quarter_round st 3 7 11 15;
    quarter_round st 0 5 10 15;
    quarter_round st 1 6 11 12;
    quarter_round st 2 7 8 13;
    quarter_round st 3 4 9 14
  done;
  let out = Bytes.make 64 '\000' in
  for i = 0 to 15 do
    store32 out (4 * i) (Int32.add st.(i) orig.(i))
  done;
  Bytes.to_string out

let chacha_xor ~key ~nonce ~counter data =
  let len = String.length data in
  let out = Bytes.make len '\000' in
  let rec go off ctr =
    if off < len then begin
      let block = chacha_block ~key ~nonce ctr in
      let n = min 64 (len - off) in
      for i = 0 to n - 1 do
        Bytes.set out (off + i)
          (Char.chr (Char.code data.[off + i] lxor Char.code block.[i]))
      done;
      go (off + n) (ctr + 1)
    end
  in
  go 0 counter;
  Bytes.to_string out

(* Poly1305 with 16-bit limbs.  Accumulator and r are 10 limbs
   (160 bits); products use 17 limbs (272 bits) before folding
   modulo p = 2^130 - 5. *)

let limb_mask = 0xffffL

let normalize a =
  for i = 0 to Array.length a - 2 do
    let carry = Int64.shift_right_logical a.(i) 16 in
    if carry <> 0L then begin
      a.(i) <- Int64.logand a.(i) limb_mask;
      a.(i + 1) <- Int64.add a.(i + 1) carry
    end
  done

(* Fold bits at or above 2^130 back as hi * 5, twice, then a
   conditional subtraction of p.  Input limbs must be normalized
   and the value below 2^272; output is 10 normalized limbs
   holding the value modulo p. *)
let reduce a =
  let a = Array.copy a in
  let fold a =
    (* hi = a >> 130, lo = a mod 2^130; result = lo + 5 * hi *)
    let out = Array.make 17 0L in
    for i = 0 to 7 do
      out.(i) <- a.(i)
    done;
    out.(8) <- Int64.logand a.(8) 3L;
    for i = 0 to 7 do
      let hi =
        Int64.logor
          (Int64.shift_right_logical a.(8 + i) 2)
          (Int64.logand (Int64.shift_left a.(9 + i) 14) limb_mask)
      in
      out.(i) <- Int64.add out.(i) (Int64.mul hi 5L)
    done;
    normalize out;
    out
  in
  let a = fold a in
  let a = fold a in
  (* a < 2^130 + small; subtract p = 2^130 - 5 if a >= p *)
  let p = Array.make 17 0L in
  p.(0) <- 0xfffbL;
  for i = 1 to 7 do
    p.(i) <- 0xffffL
  done;
  p.(8) <- 3L;
  let ge =
    let rec cmp i =
      if i < 0 then true
      else if a.(i) > p.(i) then true
      else if a.(i) < p.(i) then false
      else cmp (i - 1)
    in
    cmp 16
  in
  if ge then begin
    let borrow = ref 0L in
    for i = 0 to 16 do
      let v = Int64.sub (Int64.sub a.(i) p.(i)) !borrow in
      if v < 0L then begin
        a.(i) <- Int64.add v 0x10000L;
        borrow := 1L
      end else begin
        a.(i) <- v;
        borrow := 0L
      end
    done
  end;
  Array.sub a 0 10

let poly1305_mac ~key msg =
  (* r = le128(key[0..16]) clamped, pad = key[16..32] *)
  let r = Array.make 10 0L in
  for i = 0 to 7 do
    r.(i) <-
      Int64.of_int
        (Char.code key.[2 * i] lor (Char.code key.[2 * i + 1] lsl 8))
  done;
  (* clamp: r &= 0x0ffffffc0ffffffc0ffffffc0fffffff *)
  r.(1) <- Int64.logand r.(1) 0x0fffL;
  r.(2) <- Int64.logand r.(2) 0xfffcL;
  r.(3) <- Int64.logand r.(3) 0x0fffL;
  r.(4) <- Int64.logand r.(4) 0xfffcL;
  r.(5) <- Int64.logand r.(5) 0x0fffL;
  r.(6) <- Int64.logand r.(6) 0xfffcL;
  r.(7) <- Int64.logand r.(7) 0x0fffL;
  let acc = Array.make 10 0L in
  let len = String.length msg in
  let rec go off =
    if off < len then begin
      let n = min 16 (len - off) in
      (* acc += le(msg[off..off+n]) + 2^(8n) *)
      for i = 0 to n - 1 do
        let limb = i / 2 in
        let shift = 8 * (i mod 2) in
        acc.(limb) <-
          Int64.add acc.(limb)
            (Int64.shift_left (Int64.of_int (Char.code msg.[off + i])) shift)
      done;
      let hibit_limb = (8 * n) / 16 in
      let hibit_shift = (8 * n) mod 16 in
      acc.(hibit_limb) <-
        Int64.add acc.(hibit_limb) (Int64.shift_left 1L hibit_shift);
      normalize acc;
      (* acc = acc * r mod p *)
      let prod = Array.make 17 0L in
      for i = 0 to 9 do
        if acc.(i) <> 0L then
          for j = 0 to 9 do
            if r.(j) <> 0L then
              prod.(i + j) <-
                Int64.add prod.(i + j) (Int64.mul acc.(i) r.(j))
          done
      done;
      normalize prod;
      let reduced = reduce prod in
      Array.blit reduced 0 acc 0 10;
      go (off + n)
    end
  in
  go 0;
  (* tag = (acc mod 2^128 + pad) mod 2^128 *)
  let out = Bytes.make 16 '\000' in
  let carry = ref 0L in
  for i = 0 to 7 do
    let pad =
      Int64.of_int
        (Char.code key.[16 + 2 * i] lor (Char.code key.[17 + 2 * i] lsl 8))
    in
    let v = Int64.add (Int64.add acc.(i) pad) !carry in
    carry := Int64.shift_right_logical v 16;
    let limb = Int64.to_int (Int64.logand v limb_mask) in
    Bytes.set out (2 * i) (Char.chr (limb land 0xff));
    Bytes.set out (2 * i + 1) (Char.chr (limb lsr 8))
  done;
  Bytes.to_string out

let pad16 s =
  let r = String.length s mod 16 in
  if r = 0 then "" else String.make (16 - r) '\000'

let le64 n =
  let out = Bytes.make 8 '\000' in
  for i = 0 to 7 do
    Bytes.set out i (Char.chr ((n lsr (8 * i)) land 0xff))
  done;
  Bytes.to_string out

let aead_tag ~key ~nonce ~aad ciphertext =
  let poly_key =
    String.sub (chacha_block ~key ~nonce 0) 0 32
  in
  let mac_data =
    aad ^ pad16 aad ^ ciphertext ^ pad16 ciphertext
    ^ le64 (String.length aad)
    ^ le64 (String.length ciphertext)
  in
  poly1305_mac ~key:poly_key mac_data

let check_key_nonce key nonce =
  if String.length key <> 32 then invalid_arg "chacha key length";
  if String.length nonce <> 12 then invalid_arg "chacha nonce length"

let aead_encrypt ~key ~nonce ~aad plaintext =
  check_key_nonce key nonce;
  let ciphertext = chacha_xor ~key ~nonce ~counter:1 plaintext in
  (ciphertext, aead_tag ~key ~nonce ~aad ciphertext)

let aead_decrypt ~key ~nonce ~aad ciphertext =
  check_key_nonce key nonce;
  let plaintext = chacha_xor ~key ~nonce ~counter:1 ciphertext in
  (plaintext, aead_tag ~key ~nonce ~aad ciphertext)
