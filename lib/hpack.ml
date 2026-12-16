(* HPACK (RFC 7541) header block codec for the HTTP/2 client.
   Huffman code table is the RFC 7541 Appendix B table (verified
   against libnghttp2 deflate output for all 256 symbols plus
   random strings); static table is RFC 7541 Appendix A. *)

let huff_codes : (int * int) array =
  [|
    (0x1ff8, 13); (0x7fffd8, 23); (0xfffffe2, 28); (0xfffffe3, 28);
    (0xfffffe4, 28); (0xfffffe5, 28); (0xfffffe6, 28); (0xfffffe7, 28);
    (0xfffffe8, 28); (0xffffea, 24); (0x3ffffffc, 30); (0xfffffe9, 28);
    (0xfffffea, 28); (0x3ffffffd, 30); (0xfffffeb, 28); (0xfffffec, 28);
    (0xfffffed, 28); (0xfffffee, 28); (0xfffffef, 28); (0xffffff0, 28);
    (0xffffff1, 28); (0xffffff2, 28); (0x3ffffffe, 30); (0xffffff3, 28);
    (0xffffff4, 28); (0xffffff5, 28); (0xffffff6, 28); (0xffffff7, 28);
    (0xffffff8, 28); (0xffffff9, 28); (0xffffffa, 28); (0xffffffb, 28);
    (0x14, 6); (0x3f8, 10); (0x3f9, 10); (0xffa, 12);
    (0x1ff9, 13); (0x15, 6); (0xf8, 8); (0x7fa, 11);
    (0x3fa, 10); (0x3fb, 10); (0xf9, 8); (0x7fb, 11);
    (0xfa, 8); (0x16, 6); (0x17, 6); (0x18, 6);
    (0x0, 5); (0x1, 5); (0x2, 5); (0x19, 6);
    (0x1a, 6); (0x1b, 6); (0x1c, 6); (0x1d, 6);
    (0x1e, 6); (0x1f, 6); (0x5c, 7); (0xfb, 8);
    (0x7ffc, 15); (0x20, 6); (0xffb, 12); (0x3fc, 10);
    (0x1ffa, 13); (0x21, 6); (0x5d, 7); (0x5e, 7);
    (0x5f, 7); (0x60, 7); (0x61, 7); (0x62, 7);
    (0x63, 7); (0x64, 7); (0x65, 7); (0x66, 7);
    (0x67, 7); (0x68, 7); (0x69, 7); (0x6a, 7);
    (0x6b, 7); (0x6c, 7); (0x6d, 7); (0x6e, 7);
    (0x6f, 7); (0x70, 7); (0x71, 7); (0x72, 7);
    (0xfc, 8); (0x73, 7); (0xfd, 8); (0x1ffb, 13);
    (0x7fff0, 19); (0x1ffc, 13); (0x3ffc, 14); (0x22, 6);
    (0x7ffd, 15); (0x3, 5); (0x23, 6); (0x4, 5);
    (0x24, 6); (0x5, 5); (0x25, 6); (0x26, 6);
    (0x27, 6); (0x6, 5); (0x74, 7); (0x75, 7);
    (0x28, 6); (0x29, 6); (0x2a, 6); (0x7, 5);
    (0x2b, 6); (0x76, 7); (0x2c, 6); (0x8, 5);
    (0x9, 5); (0x2d, 6); (0x77, 7); (0x78, 7);
    (0x79, 7); (0x7a, 7); (0x7b, 7); (0x7ffe, 15);
    (0x7fc, 11); (0x3ffd, 14); (0x1ffd, 13); (0xffffffc, 28);
    (0xfffe6, 20); (0x3fffd2, 22); (0xfffe7, 20); (0xfffe8, 20);
    (0x3fffd3, 22); (0x3fffd4, 22); (0x3fffd5, 22); (0x7fffd9, 23);
    (0x3fffd6, 22); (0x7fffda, 23); (0x7fffdb, 23); (0x7fffdc, 23);
    (0x7fffdd, 23); (0x7fffde, 23); (0xffffeb, 24); (0x7fffdf, 23);
    (0xffffec, 24); (0xffffed, 24); (0x3fffd7, 22); (0x7fffe0, 23);
    (0xffffee, 24); (0x7fffe1, 23); (0x7fffe2, 23); (0x7fffe3, 23);
    (0x7fffe4, 23); (0x1fffdc, 21); (0x3fffd8, 22); (0x7fffe5, 23);
    (0x3fffd9, 22); (0x7fffe6, 23); (0x7fffe7, 23); (0xffffef, 24);
    (0x3fffda, 22); (0x1fffdd, 21); (0xfffe9, 20); (0x3fffdb, 22);
    (0x3fffdc, 22); (0x7fffe8, 23); (0x7fffe9, 23); (0x1fffde, 21);
    (0x7fffea, 23); (0x3fffdd, 22); (0x3fffde, 22); (0xfffff0, 24);
    (0x1fffdf, 21); (0x3fffdf, 22); (0x7fffeb, 23); (0x7fffec, 23);
    (0x1fffe0, 21); (0x1fffe1, 21); (0x3fffe0, 22); (0x1fffe2, 21);
    (0x7fffed, 23); (0x3fffe1, 22); (0x7fffee, 23); (0x7fffef, 23);
    (0xfffea, 20); (0x3fffe2, 22); (0x3fffe3, 22); (0x3fffe4, 22);
    (0x7ffff0, 23); (0x3fffe5, 22); (0x3fffe6, 22); (0x7ffff1, 23);
    (0x3ffffe0, 26); (0x3ffffe1, 26); (0xfffeb, 20); (0x7fff1, 19);
    (0x3fffe7, 22); (0x7ffff2, 23); (0x3fffe8, 22); (0x1ffffec, 25);
    (0x3ffffe2, 26); (0x3ffffe3, 26); (0x3ffffe4, 26); (0x7ffffde, 27);
    (0x7ffffdf, 27); (0x3ffffe5, 26); (0xfffff1, 24); (0x1ffffed, 25);
    (0x7fff2, 19); (0x1fffe3, 21); (0x3ffffe6, 26); (0x7ffffe0, 27);
    (0x7ffffe1, 27); (0x3ffffe7, 26); (0x7ffffe2, 27); (0xfffff2, 24);
    (0x1fffe4, 21); (0x1fffe5, 21); (0x3ffffe8, 26); (0x3ffffe9, 26);
    (0xffffffd, 28); (0x7ffffe3, 27); (0x7ffffe4, 27); (0x7ffffe5, 27);
    (0xfffec, 20); (0xfffff3, 24); (0xfffed, 20); (0x1fffe6, 21);
    (0x3fffe9, 22); (0x1fffe7, 21); (0x1fffe8, 21); (0x7ffff3, 23);
    (0x3fffea, 22); (0x3fffeb, 22); (0x1ffffee, 25); (0x1ffffef, 25);
    (0xfffff4, 24); (0xfffff5, 24); (0x3ffffea, 26); (0x7ffff4, 23);
    (0x3ffffeb, 26); (0x7ffffe6, 27); (0x3ffffec, 26); (0x3ffffed, 26);
    (0x7ffffe7, 27); (0x7ffffe8, 27); (0x7ffffe9, 27); (0x7ffffea, 27);
    (0x7ffffeb, 27); (0xffffffe, 28); (0x7ffffec, 27); (0x7ffffed, 27);
    (0x7ffffee, 27); (0x7ffffef, 27); (0x7fffff0, 27); (0x3ffffee, 26);
    (0x3fffffff, 30);
  |]

let static_table : (string * string) array =
  [|
    (":authority", ""); (":method", "GET");
    (":method", "POST"); (":path", "/");
    (":path", "/index.html"); (":scheme", "http");
    (":scheme", "https"); (":status", "200");
    (":status", "204"); (":status", "206");
    (":status", "304"); (":status", "400");
    (":status", "404"); (":status", "500");
    ("accept-charset", ""); ("accept-encoding", "gzip, deflate");
    ("accept-language", ""); ("accept-ranges", "");
    ("accept", ""); ("access-control-allow-origin", "");
    ("age", ""); ("allow", "");
    ("authorization", ""); ("cache-control", "");
    ("content-disposition", ""); ("content-encoding", "");
    ("content-language", ""); ("content-length", "");
    ("content-location", ""); ("content-range", "");
    ("content-type", ""); ("cookie", "");
    ("date", ""); ("etag", "");
    ("expect", ""); ("expires", "");
    ("from", ""); ("host", "");
    ("if-match", ""); ("if-modified-since", "");
    ("if-none-match", ""); ("if-range", "");
    ("if-unmodified-since", ""); ("last-modified", "");
    ("link", ""); ("location", "");
    ("max-forwards", ""); ("proxy-authenticate", "");
    ("proxy-authorization", ""); ("range", "");
    ("referer", ""); ("refresh", "");
    ("retry-after", ""); ("server", "");
    ("set-cookie", ""); ("strict-transport-security", "");
    ("transfer-encoding", ""); ("user-agent", "");
    ("vary", ""); ("via", "");
    ("www-authenticate", "");
  |]

exception Bad_hpack

(* dynamic table: newest first, size accounting name+value+32 *)
type decoder = {
  mutable dyn : (string * string) list;
  mutable dyn_size : int;
  mutable max_size : int;
}

let make_decoder () = { dyn = []; dyn_size = 0; max_size = 4096 }

let entry_size (n, v) = String.length n + String.length v + 32

let evict d =
  (* keep newest entries that fit in max_size *)
  let rec keep acc size = function
    | [] -> List.rev acc
    | x :: rest ->
        let sz = entry_size x in
        if size + sz <= d.max_size then keep (x :: acc) (size + sz) rest
        else List.rev acc
  in
  d.dyn <- keep [] 0 d.dyn;
  d.dyn_size <- List.fold_left (fun a e -> a + entry_size e) 0 d.dyn

let insert d e =
  d.dyn <- e :: d.dyn;
  d.dyn_size <- d.dyn_size + entry_size e;
  evict d

let lookup d idx =
  if idx <= 0 then raise Bad_hpack
  else if idx <= Array.length static_table then static_table.(idx - 1)
  else begin
    let j = idx - Array.length static_table - 1 in
    match List.nth_opt d.dyn j with
    | Some e -> e
    | None -> raise Bad_hpack
  end

let huff_decode (data : string) : string =
  let out = Buffer.create (String.length data * 2) in
  let code = ref 0 in
  let nbits = ref 0 in
  let total_bits = String.length data * 8 in
  let pos = ref 0 in
  let sym_of code nbits =
    let found = ref (-1) in
    Array.iteri
      (fun i (c, l) -> if l = nbits && c = code then found := i)
      huff_codes;
    !found
  in
  while !pos < total_bits do
    let byte = Char.code data.[!pos / 8] in
    let bit = (byte lsr (7 - (!pos mod 8))) land 1 in
    incr pos;
    code := (!code lsl 1) lor bit;
    incr nbits;
    if !nbits > 30 then raise Bad_hpack;
    let s = sym_of !code !nbits in
    if s >= 0 then begin
      if s = 256 then raise Bad_hpack;
      Buffer.add_char out (Char.chr s);
      code := 0;
      nbits := 0
    end
  done;
  (* padding must be all-ones prefix of EOS and < 8 bits *)
  if !nbits >= 8 then raise Bad_hpack;
  if !code <> (1 lsl !nbits) - 1 then raise Bad_hpack;
  Buffer.contents out

(* decode one header block; returns fields in wire order *)
let decode_block d (block : string) : (string * string) list =
  let len = String.length block in
  let pos = ref 0 in
  let byte () =
    if !pos >= len then raise Bad_hpack;
    let b = Char.code block.[!pos] in
    incr pos;
    b
  in
  let read_int prefix first =
    let mask = (1 lsl prefix) - 1 in
    let v = ref (first land mask) in
    if !v = mask then begin
      let shift = ref 0 in
      let cont = ref true in
      while !cont do
        let b = byte () in
        if !shift > 28 then raise Bad_hpack;
        v := !v + ((b land 0x7F) lsl !shift);
        shift := !shift + 7;
        if b land 0x80 = 0 then cont := false
      done
    end;
    !v
  in
  let read_string () =
    let first = byte () in
    let huff = first land 0x80 <> 0 in
    let slen = read_int 7 first in
    if slen < 0 || !pos + slen > len then raise Bad_hpack;
    let raw = String.sub block !pos slen in
    pos := !pos + slen;
    if huff then huff_decode raw else raw
  in
  let fields = ref [] in
  while !pos < len do
    let first = byte () in
    if first land 0x80 <> 0 then begin
      let idx = read_int 7 first in
      fields := lookup d idx :: !fields
    end
    else if first land 0xC0 = 0x40 then begin
      let idx = read_int 6 first in
      let name = if idx = 0 then read_string () else fst (lookup d idx) in
      let value = read_string () in
      let e = (name, value) in
      insert d e;
      fields := e :: !fields
    end
    else if first land 0xE0 = 0x20 then begin
      let new_max = read_int 5 first in
      if new_max > 4096 then raise Bad_hpack;
      d.max_size <- new_max;
      evict d
    end
    else begin
      (* literal without indexing (0000) / never indexed (0001) *)
      let idx = read_int 4 first in
      let name = if idx = 0 then read_string () else fst (lookup d idx) in
      let value = read_string () in
      fields := (name, value) :: !fields
    end
  done;
  List.rev !fields

(* encode helpers for the client request *)
let encode_int buf prefix_bits prefix_value value =
  let mask = (1 lsl prefix_bits) - 1 in
  if value < mask then
    Buffer.add_char buf (Char.chr (prefix_value lor value))
  else begin
    Buffer.add_char buf (Char.chr (prefix_value lor mask));
    let v = ref (value - mask) in
    while !v >= 128 do
      Buffer.add_char buf (Char.chr ((!v land 0x7F) lor 0x80));
      v := !v lsr 7
    done;
    Buffer.add_char buf (Char.chr !v)
  end

let encode_string buf s =
  encode_int buf 7 0 (String.length s);
  Buffer.add_string buf s

(* literal without indexing, new name *)
let encode_literal buf name value =
  Buffer.add_char buf '\x00';
  encode_string buf name;
  encode_string buf value

