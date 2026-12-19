(* Small string/list helpers shared by the pipeline stages. *)

(* Tail-recursive list traversals for whole-file-scale lists.
   OCaml 4.14 Stdlib List.map/mapi/filter/filter_map/concat_map/map2
   and (@) recurse once per element, so a ~180k-line .sa overflows
   the default 8MiB stack in the flattener (komodo report 60702).
   These preserve element order and left-to-right evaluation. *)
let map f xs = List.rev (List.rev_map f xs)

(* Loop helpers are top-level: a capturing local [go] allocates a
   closure on every call, and these run per line/instruction. *)
let rec mapi_go f i acc = function
  | [] -> List.rev acc
  | x :: r -> mapi_go f (i + 1) (f i x :: acc) r
let mapi f xs = mapi_go f 0 [] xs

let rec filter_go p acc = function
  | [] -> List.rev acc
  | x :: r -> filter_go p (if p x then x :: acc else acc) r
let filter p xs = filter_go p [] xs

let rec filter_map_go f acc = function
  | [] -> List.rev acc
  | x :: r ->
      (match f x with
       | Some y -> filter_map_go f (y :: acc) r
       | None -> filter_map_go f acc r)
let filter_map f xs = filter_map_go f [] xs

let rec concat_map_go f acc = function
  | [] -> List.rev acc
  | x :: r -> concat_map_go f (List.rev_append (f x) acc) r
let concat_map f xs = concat_map_go f [] xs

let rec map2_go f acc xs ys =
  match (xs, ys) with
  | [], [] -> List.rev acc
  | x :: xr, y :: yr -> map2_go f (f x y :: acc) xr yr
  | _ -> invalid_arg "Util.map2"
let map2 f xs ys = map2_go f [] xs ys

let append xs ys = List.rev_append (List.rev xs) ys

let concat xss = concat_map (fun xs -> xs) xss

(* Allocation-free prefix/suffix tests: these run per source line in
   the flattener and per emitted symbol in the ASM backend, so the
   old String.sub comparison allocated on every call. *)
let rec starts_with_go s prefix n i =
  i >= n || (s.[i] = prefix.[i] && starts_with_go s prefix n (i + 1))
let starts_with s prefix =
  let n = String.length prefix in
  String.length s >= n && starts_with_go s prefix n 0

let rec ends_with_go s suffix off m i =
  i >= m || (s.[off + i] = suffix.[i] && ends_with_go s suffix off m (i + 1))
let ends_with s suffix =
  let n = String.length s and m = String.length suffix in
  n >= m && ends_with_go s suffix (n - m) m 0

let split_on_char sep s =
  let n = String.length s in
  let parts = ref [] in
  let start = ref 0 in
  for i = 0 to n - 1 do
    if s.[i] = sep then begin
      parts := String.sub s !start (i - !start) :: !parts;
      start := i + 1
    end
  done;
  List.rev (String.sub s !start (n - !start) :: !parts)

(* Split on runs of space/tab/CR, dropping empty fields.
   Index scan with one String.sub per token; the old version consed
   every character onto a list and copied it twice per token, which
   made this the flattener's heaviest single allocator. *)
let split_ws s =
  let n = String.length s in
  let parts = ref [] in
  let start = ref (-1) in
  for i = 0 to n - 1 do
    let c = s.[i] in
    if c = ' ' || c = '\t' || c = '\r' then begin
      if !start >= 0 then begin
        parts := String.sub s !start (i - !start) :: !parts;
        start := -1
      end
    end
    else if !start < 0 then start := i
  done;
  if !start >= 0 then parts := String.sub s !start (n - !start) :: !parts;
  List.rev !parts

(* First whitespace-delimited word, or "" if none.  Avoids splitting
   the whole line when only the head token is inspected. *)
let first_word s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\r') do
    incr i
  done;
  let start = !i in
  while !i < n && s.[!i] <> ' ' && s.[!i] <> '\t' && s.[!i] <> '\r' do
    incr i
  done;
  if !i = start then "" else String.sub s start (!i - start)

let rec contains_eq s sub m i j =
  j >= m || (s.[i + j] = sub.[j] && contains_eq s sub m i (j + 1))
let rec contains_go s sub n m i =
  i + m <= n && (contains_eq s sub m i 0 || contains_go s sub n m (i + 1))
let contains s sub =
  let n = String.length s and m = String.length sub in
  m = 0 || contains_go s sub n m 0

(* Split [s] at the first occurrence of [sep] (a single char that is
   not inside double quotes); returns (before, Some after) or (s, None). *)
let rec split_once_go s sep n i in_q esc =
  if i >= n then (s, None)
  else
    let c = s.[i] in
    if esc then split_once_go s sep n (i + 1) in_q false
    else if c = '\\' && in_q then split_once_go s sep n (i + 1) in_q true
    else if c = '"' then split_once_go s sep n (i + 1) (not in_q) false
    else if c = sep && not in_q then
      (String.sub s 0 i, Some (String.sub s (i + 1) (n - i - 1)))
    else split_once_go s sep n (i + 1) in_q false
let split_once_outside_quotes s sep =
  split_once_go s sep (String.length s) 0 false false

(* Split on [sep] at paren depth 0 and outside quotes (for call args
   and parameter lists; nominal types contain parens). *)
let split_top_level s sep =
  let n = String.length s in
  let parts = ref [] in
  let depth = ref 0 and in_q = ref false and esc = ref false in
  let start = ref 0 in
  for i = 0 to n - 1 do
    let c = s.[i] in
    if !esc then esc := false
    else if c = '\\' && !in_q then esc := true
    else if c = '"' then in_q := not !in_q
    else if not !in_q then
      (match c with
       | '(' -> incr depth
       | ')' -> decr depth
       | _ when c = sep && !depth = 0 ->
           parts := String.sub s !start (i - !start) :: !parts;
           start := i + 1
       | _ -> ())
  done;
  List.rev (String.sub s !start (n - !start) :: !parts)

(* split_top_level with each segment trimmed in the same pass:
   bounds are tightened before the single substring copy, where
   map String.trim over split_top_level copied every segment
   twice.  State machine identical (negative depth, quote/escape
   handling, final segment always emitted); only segment edges
   are trimmed, quoted interiors untouched. *)
let split_top_level_trimmed s sep =
  let n = String.length s in
  let parts = ref [] in
  let depth = ref 0 and in_q = ref false and esc = ref false in
  let start = ref 0 in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' in
  let push a b =
    let a = ref a and b = ref b in
    while !a < !b && is_ws s.[!a] do incr a done;
    while !b > !a && is_ws s.[!b - 1] do decr b done;
    parts := String.sub s !a (!b - !a) :: !parts
  in
  for i = 0 to n - 1 do
    let c = s.[i] in
    if !esc then esc := false
    else if c = '\\' && !in_q then esc := true
    else if c = '"' then in_q := not !in_q
    else if not !in_q then
      (match c with
       | '(' -> incr depth
       | ')' -> decr depth
       | _ when c = sep && !depth = 0 ->
           push !start i;
           start := i + 1
       | _ -> ())
  done;
  push !start n;
  List.rev !parts

(* Trimmed substring of s[a..b) with one copy (trim (sub ...) made
   two).  Whitespace set matches String.trim. *)
let sub_trimmed s a b =
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' in
  let a = ref a and b = ref b in
  while !a < !b && is_ws s.[!a] do incr a done;
  while !b > !a && is_ws s.[!b - 1] do decr b done;
  if !a = 0 && !b = String.length s then s
  else String.sub s !a (!b - !a)

let util_is_ws c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'

(* Quote-aware comment cut: first // outside a string literal.
   [#def] values and string literals may contain //. *)
let rec strip_cut line n i in_q esc =
  if i >= n then n
  else
    let c = line.[i] in
    if esc then strip_cut line n (i + 1) in_q false
    else if c = '\\' && in_q then strip_cut line n (i + 1) in_q true
    else if c = '"' then strip_cut line n (i + 1) (not in_q) false
    else if (not in_q) && c = '/' && i + 1 < n && line.[i + 1] = '/' then i
    else strip_cut line n (i + 1) in_q false

let strip_comment line =
  let n = String.length line in
  let cut = strip_cut line n 0 false false in
  if cut = n then line else String.sub line 0 cut

(* Fused trim(strip_comment line).  Fast probe: most generated
   lines contain no '/' at all, and a // with no quote before it
   is the cut; String.index_from_opt scans at C speed.  Anything
   else (quote before //, lone '/') falls back to the exact
   quote-aware scan, so semantics are unchanged. *)
let strip_comment_trim line =
  let n = String.length line in
  let cut =
    match String.index_from_opt line 0 '/' with
    | None -> n
    | Some p ->
        if p + 1 < n && line.[p + 1] = '/' then
          (match String.index_from_opt line 0 '"' with
           | Some q when q < p -> strip_cut line n 0 false false
           | _ -> p)
        else strip_cut line n 0 false false
  in
  let rec lo a = if a < cut && util_is_ws line.[a] then lo (a + 1) else a in
  let rec hi b a = if b > a && util_is_ws line.[b - 1] then hi (b - 1) a else b in
  let a = lo 0 in
  let b = hi cut a in
  if a = 0 && b = n then line else String.sub line a (b - a)

let trim = String.trim

(* String.trim allocates a fresh copy even when nothing is
   trimmed; hot parse paths pass already-trimmed tokens. *)
let trim_fast s =
  let n = String.length s in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' in
  if n = 0 || (not (is_ws s.[0]) && not (is_ws s.[n - 1])) then s
  else String.trim s

let rec drop n xs =
  if n <= 0 then xs else match xs with [] -> [] | _ :: r -> drop (n - 1) r

let rec take_go n acc xs =
  if n <= 0 then List.rev acc
  else match xs with [] -> List.rev acc | x :: r -> take_go (n - 1) (x :: acc) r
let take n xs = take_go n [] xs

let is_ident_start c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_'
let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9')

let rec is_ident_go s b i =
  i >= b || (is_ident_char s.[i] && is_ident_go s b (i + 1))
let is_ident s =
  let n = String.length s in
  n > 0 && is_ident_start s.[0] && is_ident_go s n 1

(* is_ident over s[a..b) without copying the slice. *)
let is_ident_range s a b =
  b > a && is_ident_start s.[a] && is_ident_go s b (a + 1)

(* issue7 #20: cap whole-file reads of compiler inputs so a huge .sa
   (or include/.sab) cannot OOM the compiler before any other budget
   applies.  Default 64 MiB (largest corpus .sa is ~1.7 MB);
   SA_MAX_SOURCE_BYTES overrides with a positive byte count. *)
let max_source_bytes () =
  match Sys.getenv_opt "SA_MAX_SOURCE_BYTES" with
  | Some s ->
      (match int_of_string_opt (String.trim s) with
       | Some n when n > 0 -> n
       | _ -> 64 * 1024 * 1024)
  | None -> 64 * 1024 * 1024

let read_channel_capped ic path =
  let len = in_channel_length ic in
  let cap = max_source_bytes () in
  if len > cap then
    raise
      (Sys_error
         (Printf.sprintf
            "'%s' is %d bytes, over the %d-byte source cap (SA_MAX_SOURCE_BYTES)"
            path len cap));
  really_input_string ic len
