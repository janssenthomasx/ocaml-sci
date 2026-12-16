(* Pure ClientHello JA3/JA4 fingerprints.  Mirrors sci
   src/runtime/sa_tls_shaped_ja3.zig (parseHello / buildJa3String /
   buildJa4 / isGrease / writeOut); see ja3ja4.mli and
   docs/TLS_SHAPED_BATCH.md. *)

let status_ok = 0
let status_invalid = -22
let status_no_memory = -12
let status_truncated = 9

type hello_info = {
  legacy_version : int;
  ciphers : int list;
  extensions : int list;
  curves : int list;
  point_formats : int list;
  supported_versions : int list;
  sigalgs : int list;
  has_sni : bool;
  alpn_first_char : char;
  alpn_last_char : char;
}

let is_grease v = v land 0xff = v lsr 8 && v land 0x0f = 0x0a

(* ---- bounded reader, sci Reader ---- *)

type reader = { b : string; mutable i : int }

let remaining r = String.length r.b - r.i

let u8v r =
  if remaining r < 1 then None
  else begin
    let v = Char.code r.b.[r.i] in
    r.i <- r.i + 1;
    Some v
  end

let u16v r =
  if remaining r < 2 then None
  else begin
    let v = (Char.code r.b.[r.i] lsl 8) lor Char.code r.b.[r.i + 1] in
    r.i <- r.i + 2;
    Some v
  end

let skip r n =
  if n < 0 || remaining r < n then None
  else begin
    r.i <- r.i + n;
    Some ()
  end

let take r n =
  if n < 0 || remaining r < n then None
  else begin
    let s = String.sub r.b r.i n in
    r.i <- r.i + n;
    Some s
  end

(* Collect u16s from [bytes], GREASE-filtered when [grease] holds,
   capped at [cap] entries (sci fixed arrays; overflow dropped). *)
let collect_u16 ~grease ~cap bytes =
  let acc = ref [] in
  let count = ref 0 in
  let i = ref 0 in
  while !i + 2 <= String.length bytes do
    let v = (Char.code bytes.[!i] lsl 8) lor Char.code bytes.[!i + 1] in
    i := !i + 2;
    if (not grease || not (is_grease v)) && !count < cap then begin
      acc := v :: !acc;
      incr count
    end
  done;
  List.rev !acc

let parse_hello msg =
  let r = { b = msg; i = 0 } in
  let ( let* ) = Option.bind in
  let* mtype = u8v r in
  if mtype <> 1 then None
  else
    let* _ = u8v r in
    let* _ = u8v r in
    let* _ = u8v r in
    let* legacy_version = u16v r in
    let* () = skip r 32 in
    let* sid_len = u8v r in
    let* () = skip r sid_len in
    let* cipher_len = u16v r in
    let* cipher_bytes = take r cipher_len in
    let ciphers = collect_u16 ~grease:true ~cap:128 cipher_bytes in
    let* comp_len = u8v r in
    let* () = skip r comp_len in
    let base =
      {
        legacy_version;
        ciphers;
        extensions = [];
        curves = [];
        point_formats = [];
        supported_versions = [];
        sigalgs = [];
        has_sni = false;
        alpn_first_char = '\000';
        alpn_last_char = '\000';
      }
    in
    if r.i >= String.length r.b then Some base
    else
      let* ext_total = u16v r in
      let* ext_bytes = take r ext_total in
      let er = { b = ext_bytes; i = 0 } in
      let extensions = ref [] in
      let ext_count = ref 0 in
      let curves = ref [] in
      let point_formats = ref [] in
      let supported_versions = ref [] in
      let sigalgs = ref [] in
      let has_sni = ref false in
      let alpn_first = ref '\000' in
      let alpn_last = ref '\000' in
      let push_capped cap acc v =
        if List.length !acc < cap then acc := v :: !acc
      in
      (* sci: while at least 4 bytes remain; a truncated extension
         body breaks the loop and keeps what was collected. *)
      let stop = ref false in
      while (not !stop) && remaining er >= 4 do
        match (u16v er, u16v er) with
        | Some etype, Some elen -> (
            match take er elen with
            | None -> stop := true
            | Some edata ->
                if not (is_grease etype) && !ext_count < 128 then begin
                  extensions := etype :: !extensions;
                  incr ext_count
                end;
                (match etype with
                | 0 -> has_sni := true
                | 10 ->
                    let gr = { b = edata; i = 0 } in
                    (match u16v gr with
                    | Some glen -> (
                        match take gr glen with
                        | Some gbytes ->
                            List.iter (push_capped 64 curves)
                              (collect_u16 ~grease:true ~cap:64 gbytes)
                        | None -> ())
                    | None -> ())
                | 11 ->
                    if String.length edata >= 1 then begin
                      let n = Char.code edata.[0] in
                      let m = min n (String.length edata - 1) in
                      for k = 0 to m - 1 do
                        push_capped 32 point_formats
                          (Char.code edata.[1 + k])
                      done
                    end
                | 13 ->
                    let sr = { b = edata; i = 0 } in
                    (match u16v sr with
                    | Some slen -> (
                        match take sr slen with
                        | Some sbytes ->
                            (* sci does not GREASE-filter sigalgs. *)
                            List.iter (push_capped 64 sigalgs)
                              (collect_u16 ~grease:false ~cap:64 sbytes)
                        | None -> ())
                    | None -> ())
                | 16 ->
                    let ar = { b = edata; i = 0 } in
                    (match u16v ar with
                    | Some alen -> (
                        match take ar alen with
                        | Some abytes ->
                            let ai = ref 0 in
                            let first = ref true in
                            let bad = ref false in
                            while (not !bad) && !ai < String.length abytes do
                              let plen = Char.code abytes.[!ai] in
                              ai := !ai + 1;
                              if !ai + plen > String.length abytes then
                                bad := true
                              else begin
                                if plen > 0 then begin
                                  if !first then begin
                                    alpn_first := abytes.[!ai];
                                    first := false
                                  end;
                                  alpn_last := abytes.[!ai + plen - 1]
                                end;
                                ai := !ai + plen
                              end
                            done
                        | None -> ())
                    | None -> ())
                | 43 ->
                    if String.length edata >= 1 then begin
                      let n = Char.code edata.[0] in
                      let m = min n (String.length edata - 1) in
                      let vbytes = String.sub edata 1 m in
                      List.iter (push_capped 16 supported_versions)
                        (collect_u16 ~grease:true ~cap:16 vbytes)
                    end
                | _ -> ()))
        | _ -> stop := true
      done;
      Some
        {
          base with
          extensions = List.rev !extensions;
          curves = List.rev !curves;
          point_formats = List.rev !point_formats;
          supported_versions = List.rev !supported_versions;
          sigalgs = List.rev !sigalgs;
          has_sni = !has_sni;
          alpn_first_char = !alpn_first;
          alpn_last_char = !alpn_last;
        }

(* ---- hashes ---- *)

let md5_hex s = Digest.to_hex (Digest.string s)

let sha256_hex s =
  let open Int32 in
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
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
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let rotr x n = logor (shift_right_logical x n) (shift_left x (32 - n)) in
  let len = String.length s in
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  let padded_len = ((len + 9 + 63) / 64) * 64 in
  let buf = Bytes.make padded_len '\000' in
  Bytes.blit_string s 0 buf 0 len;
  Bytes.set buf len '\x80';
  for i = 0 to 7 do
    Bytes.set buf
      (padded_len - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bitlen (8 * i)) 0xffL)))
  done;
  let w = Array.make 64 0l in
  for block = 0 to padded_len / 64 - 1 do
    for t = 0 to 15 do
      let o = block * 64 + t * 4 in
      w.(t) <-
        List.fold_left
          (fun acc j ->
            logor (shift_left acc 8)
              (of_int (Char.code (Bytes.get buf (o + j)))))
          0l [ 0; 1; 2; 3 ]
    done;
    for t = 16 to 63 do
      let s0 =
        logxor (rotr w.(t - 15) 7)
          (logxor (rotr w.(t - 15) 18) (shift_right_logical w.(t - 15) 3))
      in
      let s1 =
        logxor (rotr w.(t - 2) 17)
          (logxor (rotr w.(t - 2) 19) (shift_right_logical w.(t - 2) 10))
      in
      w.(t) <- add w.(t - 16) (add s0 (add w.(t - 7) s1))
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for t = 0 to 63 do
      let s1 = logxor (rotr !e 6) (logxor (rotr !e 11) (rotr !e 25)) in
      let ch = logxor (logand !e !f) (logand (lognot !e) !g) in
      let t1 = add !hh (add s1 (add ch (add k.(t) w.(t)))) in
      let s0 = logxor (rotr !a 2) (logxor (rotr !a 13) (rotr !a 22)) in
      let maj = logxor (logand !a !b) (logxor (logand !a !c) (logand !b !c)) in
      let t2 = add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := add !d t1;
      d := !c;
      c := !b;
      b := !a;
      a := add t1 t2
    done;
    h.(0) <- add h.(0) !a;
    h.(1) <- add h.(1) !b;
    h.(2) <- add h.(2) !c;
    h.(3) <- add h.(3) !d;
    h.(4) <- add h.(4) !e;
    h.(5) <- add h.(5) !f;
    h.(6) <- add h.(6) !g;
    h.(7) <- add h.(7) !hh
  done;
  let out = Buffer.create 64 in
  Array.iter (fun x -> Buffer.add_string out (Printf.sprintf "%08lx" x)) h;
  Buffer.contents out

let ja4_hash12 s = String.sub (sha256_hex s) 0 12

(* ---- JA3 / JA4 construction ---- *)

let join_dec vals =
  String.concat "-" (List.map string_of_int vals)

let ja3_string_of_info info =
  String.concat ","
    [
      string_of_int info.legacy_version;
      join_dec info.ciphers;
      join_dec info.extensions;
      join_dec info.curves;
      join_dec info.point_formats;
    ]

let ja3_of_info info = md5_hex (ja3_string_of_info info)

let hex4 v = Printf.sprintf "%04x" v

let ja4_of_info info =
  let ver =
    List.fold_left max info.legacy_version info.supported_versions
  in
  let ver_code =
    match ver with
    | 0x0304 -> "13"
    | 0x0303 -> "12"
    | 0x0302 -> "11"
    | 0x0301 -> "10"
    | _ -> "00"
  in
  let cipher_part =
    match info.ciphers with
    | [] -> "000000000000"
    | cs ->
        let sorted = List.sort compare cs in
        ja4_hash12 (String.concat "," (List.map hex4 sorted))
  in
  let exts =
    List.filter (fun e -> e <> 0 && e <> 16) info.extensions
  in
  let ext_part =
    if exts = [] && info.sigalgs = [] then "000000000000"
    else begin
      let sorted = List.sort compare exts in
      let input = String.concat "," (List.map hex4 sorted) in
      let input =
        match info.sigalgs with
        | [] -> input
        | ss -> input ^ "_" ^ String.concat "," (List.map hex4 ss)
      in
      ja4_hash12 input
    end
  in
  let cc = min (List.length info.ciphers) 99 in
  let ec = min (List.length info.extensions) 99 in
  let a = if info.alpn_first_char <> '\000' then info.alpn_first_char else '0' in
  let l = if info.alpn_last_char <> '\000' then info.alpn_last_char else '0' in
  Printf.sprintf "t%s%s%02d%02d%c%c_%s_%s" ver_code
    (if info.has_sni then "d" else "i")
    cc ec a l cipher_part ext_part

let ja3_string_of_hello msg = Option.map ja3_string_of_info (parse_hello msg)
let ja3_of_hello msg = Option.map ja3_of_info (parse_hello msg)
let ja4_of_hello msg = Option.map ja4_of_info (parse_hello msg)

let write_out ~cap ~bytes =
  let len = String.length bytes in
  if cap < 0 then (status_invalid, "")
  else if cap = 0 then (status_ok, "")
  else if cap < len then (status_truncated, String.sub bytes 0 cap)
  else (status_ok, bytes)
