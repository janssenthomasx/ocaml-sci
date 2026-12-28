(* Definition-level SLA incremental cache, layer 1 (2026-12-24).

   Mirror of the SA backend definition cache (layola13/ocaml-sci
   branch bear-defcache-skeleton-20261224 commit e4123d0, spec
   docs/DEF_CACHE.md units 1-4; bear trial reported successful
   2026-12-24, user order 2026-12-23 23:10 CST: promote the
   bear+chouxiaoya incremental cache to SLA after the trial).
   This layer is the SLA-source analogue of backend unit 1:

   - [split_definitions]: SLA source split into top-level
     definitions ([fn]/[struct]/[enum]/[const]/[type]/[impl]/
     [trait]/[macro], [pub]/[extern] forms, [@import]/[@test]/
     [@overload]/[@no_mangle], plus a [Preamble] pseudo-definition
     for text before the first definition).  Sections partition
     the source byte-for-byte: concatenating them in order is the
     source, exactly.  Comments and blank lines between
     definitions belong to the preceding section (backend rule).
   - Per-definition hash: Digest hex of the section.
   - Reference graph ([extract_edges]): an identifier mention of
     another top-level name is an edge ([Call] when immediately
     followed by [(], else [Ref]).  Conservative
     over-approximations, closure only ever widens:
     * method names declared inside [impl]/[trait] sections map
       back to that section ([Method] edge), because a call site
       [x.m()] never mentions the impl by name;
     * every definition depends on each [Preamble]/[Import]
       definition ([Global] edge): imported names are not
       definitions of this file, so an import/preamble change
       invalidates the whole unit rather than guessing;
     * a mention of a duplicated base name edges to every
       definition carrying that base name (duplicates are
       disambiguated with a [#n] suffix, backend rule);
     * generic parameters, field names and locals that happen to
       spell a top-level name also edge.  Mentions inside line
       comments, string literals and template-literal text do
       NOT edge (they cannot be references); template
       interpolations are scanned as code.
   - Invalidation closure ([plan]): changed/new definitions plus
     deleted names as seeds, closed under reverse dependents
     over the union of stored and current edges (an edge removed
     by this edit, or pointing at a just-deleted definition,
     still invalidates its dependents once).
   - Replaceable storage ([STORE], backend pattern): [Duck_store]
     is production (vendored [lib/duck_db.ml]; tables
     [sla_defs(name,hash,section)] + [sla_edges(src,dst,kind)] +
     [sla_meta(k,v)], named apart from the backend tables so one
     directory can hold both layers); [File_store] (Marshal
     whole-state file) is the correctness witness that the
     interface is not duck-shaped.

   Layer boundary, stated plainly: NO lowering splice yet and the
   default dump-sa/build path is untouched (nothing calls this
   module).  A stored section here is SLA source text, not a
   lowered SA section; reusing it does not yet skip any frontend
   work.  Next layer: skeleton lowering (imports/types/externs
   verbatim + closure bodies + signatures of the rest), reused
   SA sections spliced in source order, byte-identical to
   whole-module lowering, any doubt falling back to whole-module
   lowering with the reason on stderr; then the std SLA hot
   package.  [type]/[trait] are recognised textually even where
   the current parser subset rejects them, so the partition
   stays exact if the surface grows. *)

type kind =
  | Preamble
  | Import
  | Func
  | Extern
  | Struct
  | Enum
  | Const
  | Type_alias
  | Impl
  | Trait
  | Macro
  | Test
  | Other

type def = {
  name : string;
  kind : kind;
  hash : string; (* Digest hex of [section] *)
  section : string;
  offset : int; (* byte offset of [section] in the source *)
}

type edge_kind = Call | Ref | Method | Global

type edge = { src : string; dst : string; ekind : edge_kind }

let kind_name = function
  | Preamble -> "preamble" | Import -> "import" | Func -> "func"
  | Extern -> "extern" | Struct -> "struct" | Enum -> "enum"
  | Const -> "const" | Type_alias -> "type" | Impl -> "impl"
  | Trait -> "trait" | Macro -> "macro" | Test -> "test"
  | Other -> "other"

let edge_kind_name = function
  | Call -> "call" | Ref -> "ref" | Method -> "method"
  | Global -> "global"

let hash_of section = Digest.to_hex (Digest.string section)

let reassemble defs =
  let buf = Buffer.create 1024 in
  List.iter (fun d -> Buffer.add_string buf d.section) defs;
  Buffer.contents buf

(* ---------- lexical helpers (textual; no parser dependency) ---------- *)

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let is_ident_char c =
  is_ident_start c || (c >= '0' && c <= '9')

let skip_ws_comments s i =
  let n = String.length s in
  let i = ref i in
  let rec loop () =
    if !i < n then
      match s.[!i] with
      | ' ' | '\t' | '\n' | '\r' -> incr i; loop ()
      | '/' when !i + 1 < n && s.[!i + 1] = '/' ->
          while !i < n && s.[!i] <> '\n' do incr i done;
          loop ()
      | _ -> ()
  in
  loop ();
  !i

let read_ident s i =
  let n = String.length s in
  if i >= n || not (is_ident_start s.[i]) then None
  else begin
    let j = ref (i + 1) in
    while !j < n && is_ident_char s.[!j] do incr j done;
    Some (String.sub s i (!j - i), !j)
  end

(* [i] at the opening quote; returns index just past the closing
   quote, or end of input for an unterminated literal. *)
let skip_string s i =
  let n = String.length s in
  let i = ref (i + 1) in
  let rec loop () =
    if !i < n then
      match s.[!i] with
      | '\\' -> i := min n (!i + 2); loop ()
      | '"' -> incr i
      | _ -> incr i; loop ()
  in
  loop ();
  !i

(* Raw inner text of the string literal at [i] (no decoding: the
   name only has to be stable, not interpreted). *)
let string_inner s i =
  let stop = skip_string s i in
  let closed = stop > i + 1 && s.[stop - 1] = '"' in
  let upto = if closed then stop - 1 else stop in
  if upto <= i + 1 then "" else String.sub s (i + 1) (upto - i - 1)

(* Skip a balanced [<...>] generic parameter/argument list at [i]
   (textual: nested [<>] counted, [->] inside bounds would skew
   it; a skewed skip only misnames an [impl], never the
   partition).  Returns [i] unchanged when not at [<]. *)
let skip_angles s i =
  let n = String.length s in
  if i >= n || s.[i] <> '<' then i
  else begin
    let depth = ref 0 in
    let i = ref i in
    while !i < n && (!depth > 0 || s.[!i] = '<') do
      (match s.[!i] with
       | '<' -> incr depth
       | '>' -> decr depth
       | _ -> ());
      incr i
    done;
    !i
  end

(* ---------- definition splitting ---------- *)

(* Parse a declaration header starting at [i] (an identifier start
   or [@]).  Returns [(name, kind)] when a top-level definition
   starts there.  Only called at brace/paren/bracket depth 0 with
   the previous significant token being start-of-input, [;] or
   [}], so e.g. the [fn] in [type F = fn(i32) -> i32;] is not a
   false start. *)
let rec decl_header s i =
  let n = String.length s in
  if i < n && s.[i] = '@' then
    match read_ident s (i + 1) with
    | None -> None
    | Some ("import", j) ->
        let j = skip_ws_comments s j in
        if j < n && s.[j] = '"' then
          Some ("@import:" ^ string_inner s j, Import)
        else Some ("@import", Import)
    | Some ("test", j) ->
        let j = skip_ws_comments s j in
        if j < n && s.[j] = '"' then
          Some ("@test:" ^ string_inner s j, Test)
        else Some ("@test", Test)
    | Some ("overload", j) ->
        (match read_ident s (skip_ws_comments s j) with
         | Some (ty, _) -> Some ("impl:" ^ ty, Impl)
         | None -> Some ("impl:?", Impl))
    | Some ("no_mangle", j) -> decl_header s (skip_ws_comments s j)
    | Some (("capability" | "fails"), j) ->
        (* Stacked contract attributes annotate the following
           [fn]/[extern fn]: the section is that definition
           (name/kind from it, hash covering the annotation
           text), not an anonymous [@capability] other, so a
           cap change rehashes the extern/func section and
           the splice audit sees the real definition. *)
        let j = skip_ws_comments s j in
        let j =
          if j < n && s.[j] = '(' then begin
            let depth = ref 0 in
            let k = ref j in
            while !k < n && (!depth > 0 || s.[!k] = '(') do
              (match s.[!k] with
               | '(' -> incr depth
               | ')' -> decr depth
               | _ -> ());
              incr k
            done;
            !k
          end else j
        in
        let j = skip_ws_comments s j in
        if j < n && s.[j] = '@' then decl_header s j
        else
          (match read_ident s j with
           | Some (word, j') -> decl_after_prefix s word j' false
           | None -> Some ("@capability", Other))
    | Some (word, _) -> Some ("@" ^ word, Other)
  else
    match read_ident s i with
    | None -> None
    | Some (word, j) -> decl_after_prefix s word j false

and decl_after_prefix s word j is_extern =
  let n = String.length s in
  match word with
  | "pub" | "async" | "unsafe" ->
      (match read_ident s (skip_ws_comments s j) with
       | Some (w, j') -> decl_after_prefix s w j' is_extern
       | None -> None)
  | "extern" ->
      let j = skip_ws_comments s j in
      let j = if j < n && s.[j] = '"' then skip_string s j else j in
      let j = skip_ws_comments s j in
      if j < n && s.[j] = '{' then Some ("extern:block", Extern)
      else
        (match read_ident s j with
         | Some (w, j') -> decl_after_prefix s w j' true
         | None -> None)
  | "fn" ->
      (match read_ident s (skip_ws_comments s j) with
       | Some (name, _) -> Some (name, if is_extern then Extern else Func)
       | None -> Some ("fn", if is_extern then Extern else Func))
  | "struct" | "enum" | "const" | "trait" | "type" | "macro"
  | "union" | "mod" ->
      let kind =
        match word with
        | "struct" -> Struct | "enum" -> Enum | "const" -> Const
        | "trait" -> Trait | "type" -> Type_alias
        | "macro" -> Macro | _ -> Other
      in
      (match read_ident s (skip_ws_comments s j) with
       | Some (name, _) -> Some (name, kind)
       | None -> Some (word, kind))
  | "impl" ->
      let j = skip_angles s (skip_ws_comments s j) in
      (match read_ident s (skip_ws_comments s j) with
       | None -> Some ("impl:?", Impl)
       | Some (first, j) ->
           let j = skip_angles s (skip_ws_comments s j) in
           (match read_ident s (skip_ws_comments s j) with
            | Some ("for", j) ->
                (match read_ident s (skip_ws_comments s j) with
                 | Some (ty, _) -> Some ("impl:" ^ ty, Impl)
                 | None -> Some ("impl:" ^ first, Impl))
            | _ -> Some ("impl:" ^ first, Impl)))
  | _ -> None

type frame = Tmpl | Interp of int (* brace depth before [${] *)

(* One textual pass collecting definition starts.  Strings,
   template-literal text and line comments are skipped for
   structure (braces inside them do not count); template
   interpolations are code.  [prev] is the previous significant
   character (identifiers collapse to ['a'], strings to ['"']).
   AX: [definition_scan] also returns the end state (depths,
   template stack, [prev]) so the seed path can prove a
   one-section edit leaves the scan state at the section
   boundary unchanged and skip re-splitting the whole source. *)
let definition_scan s =
  let n = String.length s in
  let starts = ref [] in
  let brace = ref 0 and paren = ref 0 and bracket = ref 0 in
  let stack : frame list ref = ref [] in
  let prev : char option ref = ref None in
  let at_top () = !brace = 0 && !paren = 0 && !bracket = 0 in
  let boundary () =
    match !prev with None | Some ';' | Some '}' -> true | _ -> false
  in
  let i = ref 0 in
  while !i < n do
    match !stack with
    | Tmpl :: _ ->
        (match s.[!i] with
         | '\\' -> i := min n (!i + 2)
         | '`' -> stack := List.tl !stack; prev := Some '`'; incr i
         | '$' when !i + 1 < n && s.[!i + 1] = '{' ->
             stack := Interp !brace :: !stack;
             incr brace;
             i := !i + 2
         | _ -> incr i)
    | _ ->
        (match s.[!i] with
         | ' ' | '\t' | '\n' | '\r' -> incr i
         | '/' when !i + 1 < n && s.[!i + 1] = '/' ->
             while !i < n && s.[!i] <> '\n' do incr i done
         | '"' -> i := skip_string s !i; prev := Some '"'
         | '`' -> stack := Tmpl :: !stack; incr i
         | '{' -> incr brace; prev := Some '{'; incr i
         | '}' ->
             decr brace;
             (match !stack with
              | Interp base :: rest when !brace = base ->
                  stack := rest
              | _ -> ());
             prev := Some '}';
             incr i
         | '(' -> incr paren; prev := Some '('; incr i
         | ')' -> decr paren; prev := Some ')'; incr i
         | '[' -> incr bracket; prev := Some '['; incr i
         | ']' -> decr bracket; prev := Some ']'; incr i
         | '@' when at_top () && boundary () ->
             (match decl_header s !i with
              | Some (name, kind) ->
                  starts := (!i, name, kind) :: !starts
              | None -> ());
             prev := Some '@';
             incr i
         | c when is_ident_start c ->
             (* layer2b-69: scan the ident span without
                allocating its text (was [read_ident] substring
                per ident, then [decl_header] re-read it);
                materialize the word only at a top-level
                boundary, where [decl_after_prefix] is exactly
                [decl_header]'s ident path. *)
             let start = !i in
             let j = ref (start + 1) in
             while !j < n && is_ident_char s.[!j] do incr j done;
             i := !j;
             if at_top () && boundary () then
               (match
                  decl_after_prefix s
                    (String.sub s start (!j - start)) !j false
                with
                | Some (name, kind) ->
                    starts := (start, name, kind) :: !starts
                | None -> ());
             prev := Some 'a'
         | c -> prev := Some c; incr i)
  done;
  (List.rev !starts, (!brace, !paren, !bracket, !stack, !prev))

let definition_starts s = fst (definition_scan s)

let split_definitions_uncached source =
  let n = String.length source in
  let starts = definition_starts source in
  let bounds =
    match starts with
    | [] -> if n = 0 then [] else [ (0, "__preamble__", Preamble) ]
    | (0, _, _) :: _ -> starts
    | _ -> (0, "__preamble__", Preamble) :: starts
  in
  let seen : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let rec build = function
    | [] -> []
    | [ (off, name, kind) ] -> [ (off, n, name, kind) ]
    | (off, name, kind) :: ((next, _, _) :: _ as rest) ->
        (off, next, name, kind) :: build rest
  in
  List.map
    (fun (off, upto, name, kind) ->
       let section = String.sub source off (upto - off) in
       let count = try Hashtbl.find seen name with Not_found -> 0 in
       Hashtbl.replace seen name (count + 1);
       let name =
         if count = 0 then name
         else Printf.sprintf "%s#%d" name (count + 1)
       in
       { name; kind;
         hash =
           Digest.to_hex (Digest.substring source off (upto - off));
         section; offset = off })
    (build bounds)

(* Layer 2b step 57: in-process memo for [split_definitions],
   same shape as the step-52/53 memos.  Every compile split
   both sources in [single_changed_def] (definition scan,
   per-section [String.sub] copies and hashes -- 400 of each
   on the chain), and successive compiles re-split last
   round's current source as this round's prev; skeleton
   building splits the current source again.  Keep the two
   most recent splits keyed by exact source text (never a
   digest: a hit must be the same text, not a probable one),
   so retention is bounded to two programs and a miss is
   just the old computation.  [def] records have no mutable
   fields and no caller mutates the list, so sharing a hit
   is identical to re-splitting.  A one-shot process simply
   never hits twice. *)
let split_definitions_memo : (string * def list) list ref = ref []

let split_definitions source =
  match
    List.find_opt (fun (src, _) -> src = source)
      !split_definitions_memo
  with
  | Some (_, defs) -> defs
  | None ->
      let defs = split_definitions_uncached source in
      split_definitions_memo :=
        (source, defs)
        :: (match
              List.filter
                (fun (src, _) -> src <> source)
                !split_definitions_memo
            with
            | first :: _ -> [ first ]
            | [] -> []);
      defs

(* ---------- reference graph ---------- *)

let base_name name =
  match String.index_opt name '#' with
  | Some k -> String.sub name 0 k
  | None -> name

(* AX seed-path split skip: when the whole prev->cur diff
   lies strictly inside one [Func] definition section, the
   current split is the previous split with that one
   section replaced -- no whole-source [definition_starts]
   scan, no per-section copies or hashes for the unchanged
   definitions.  Proof obligations, any doubt returning
   [None] for the full split:
   - common prefix/suffix (chunked [String.sub] equality,
     refined per byte) confines the diff to the interior
     of one prev [Func] section, touching neither its
     start nor its end;
   - scanning the new section alone yields exactly its
     own [(0, base, Func)] start, as scanning the prev
     section does, and both scans end in the same state
     (depths, template stack, previous significant char).
     A recorded definition start is top-level with a
     boundary predecessor, which the section-alone scan's
     initial state matches for every decision the scan
     makes, so identical end state plus identical suffix
     text gives identical starts for the whole suffix;
   - the new section hash differs, so the verdict matches
     the hash-based detection below exactly.
   The constructed split is primed into the step-57 memo,
   so [reuse_prev_prog]'s split of the current source is
   a hit; unchanged sections are shared, never copied. *)
let common_prefix_len a b =
  let n = min (String.length a) (String.length b) in
  let rec refine i stop =
    if i < stop && a.[i] = b.[i] then refine (i + 1) stop
    else i
  in
  let rec chunk i =
    if i >= n then n
    else
      let m = min 4096 (n - i) in
      if String.sub a i m = String.sub b i m then chunk (i + m)
      else refine i (i + m)
  in
  chunk 0

let common_suffix_len a b limit =
  let la = String.length a and lb = String.length b in
  let rec refine k =
    if k < limit && a.[la - 1 - k] = b.[lb - 1 - k] then
      refine (k + 1)
    else k
  in
  let rec chunk k =
    if k >= limit then limit
    else
      let m = min 4096 (limit - k) in
      if
        String.sub a (la - k - m) m
        = String.sub b (lb - k - m) m
      then chunk (k + m)
      else refine k
  in
  chunk 0

let split_definitions_of_edit ~prev_source ~source =
  try
    if prev_source = source then None
    else
      let plen = String.length prev_source in
      let clen = String.length source in
      let p = common_prefix_len prev_source source in
      let sfx =
        common_suffix_len prev_source source
          (min plen clen - p)
      in
      let prev_diff_end = plen - sfx in
      let prev_defs = split_definitions prev_source in
      match
        List.find_opt
          (fun d ->
             d.kind = Func && d.offset < p
             && prev_diff_end
                < d.offset + String.length d.section)
          prev_defs
      with
      | None -> None
      | Some d ->
          let delta = clen - plen in
          let section =
            String.sub source d.offset
              (String.length d.section + delta)
          in
          let hash = hash_of section in
          if hash = d.hash || section = d.section then None
          else
            let base = base_name d.name in
            let prev_starts, prev_end =
              definition_scan d.section
            in
            let cur_starts, cur_end = definition_scan section in
            if
              prev_starts <> [ (0, base, Func) ]
              || cur_starts <> [ (0, base, Func) ]
              || prev_end <> cur_end
            then None
            else
              let cur_defs =
                List.map
                  (fun e ->
                     if e.offset < d.offset then e
                     else if e.offset = d.offset then
                       { d with section; hash }
                     else { e with offset = e.offset + delta })
                  prev_defs
              in
              split_definitions_memo :=
                (source, cur_defs)
                :: (match
                      List.filter
                        (fun (src, _) -> src <> source)
                        !split_definitions_memo
                    with
                    | first :: _ -> [ first ]
                    | [] -> []);
              Some d.name
  with _ -> None

(* Identifier tokens of a section, code only (comments, string
   and template text skipped, interpolations scanned), each with
   whether the next significant character is [(]. *)
let code_idents s =
  let n = String.length s in
  let acc = ref [] in
  let brace = ref 0 in
  let stack : frame list ref = ref [] in
  let i = ref 0 in
  while !i < n do
    match !stack with
    | Tmpl :: _ ->
        (match s.[!i] with
         | '\\' -> i := min n (!i + 2)
         | '`' -> stack := List.tl !stack; incr i
         | '$' when !i + 1 < n && s.[!i + 1] = '{' ->
             stack := Interp !brace :: !stack;
             incr brace;
             i := !i + 2
         | _ -> incr i)
    | _ ->
        (match s.[!i] with
         | '/' when !i + 1 < n && s.[!i + 1] = '/' ->
             while !i < n && s.[!i] <> '\n' do incr i done
         | '"' -> i := skip_string s !i
         | '`' -> stack := Tmpl :: !stack; incr i
         | '{' -> incr brace; incr i
         | '}' ->
             decr brace;
             (match !stack with
              | Interp base :: rest when !brace = base ->
                  stack := rest
              | _ -> ());
             incr i
         | c when is_ident_start c ->
             (match read_ident s !i with
              | Some (tok, j) ->
                  let k = skip_ws_comments s j in
                  acc := (tok, k < n && s.[k] = '(') :: !acc;
                  i := j
              | None -> incr i)
         | _ -> incr i)
  done;
  List.rev !acc

(* Method names declared by an [impl]/[trait] section: [fn NAME]
   occurrences.  Operator overloads ([fn +]) have no name token
   and are reached through the [impl:T] type mention instead. *)
let method_names d =
  let toks = code_idents d.section in
  let rec go = function
    | ("fn", _) :: (name, _) :: rest -> name :: go rest
    | _ :: rest -> go rest
    | [] -> []
  in
  go toks

let extract_edges defs =
  let by_base : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let by_method : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let add_to tbl key name =
    let cur = try Hashtbl.find tbl key with Not_found -> [] in
    if not (List.mem name cur) then Hashtbl.replace tbl key (name :: cur)
  in
  List.iter
    (fun d ->
       (match d.kind with
        | Preamble | Import -> ()
        | _ -> add_to by_base (base_name d.name) d.name);
       (match d.kind with
        | Impl | Trait ->
            List.iter (fun m -> add_to by_method m d.name)
              (method_names d)
        | _ -> ()))
    defs;
  let globals =
    List.filter_map
      (fun d ->
         match d.kind with
         | Preamble | Import -> Some d.name
         | _ -> None)
      defs
  in
  let edges_of d =
    let found : (string * edge_kind, unit) Hashtbl.t =
      Hashtbl.create 16
    in
    let add dst ekind =
      if dst <> d.name then Hashtbl.replace found (dst, ekind) ()
    in
    List.iter (fun g -> add g Global) globals;
    List.iter
      (fun (tok, is_call) ->
         (match Hashtbl.find_opt by_base tok with
          | Some dsts ->
              List.iter (fun dst -> add dst (if is_call then Call else Ref)) dsts
          | None -> ());
         (match Hashtbl.find_opt by_method tok with
          | Some dsts -> List.iter (fun dst -> add dst Method) dsts
          | None -> ()))
      (code_idents d.section);
    Hashtbl.fold
      (fun (dst, ekind) () acc -> { src = d.name; dst; ekind } :: acc)
      found []
    |> List.sort (fun a b ->
           compare (a.dst, edge_kind_name a.ekind)
             (b.dst, edge_kind_name b.ekind))
  in
  List.concat_map edges_of defs

(* ---------- invalidation closure ---------- *)

type plan = {
  defs : def list;
  edges : edge list; (* current edges *)
  changed : string list; (* new or hash-different, source order *)
  deleted : string list; (* stored names no longer present *)
  closure : string list;
      (* current definitions to rebuild: [changed] plus reverse
         dependents over union(stored, current) edges, source
         order.  Deleted names seed the closure but are not in
         it (they no longer exist to rebuild). *)
  reused : string list; (* current definitions outside [closure] *)
}

let plan ~stored ~stored_edges source =
  let defs = split_definitions source in
  let edges = extract_edges defs in
  let stored_hash : (string, string) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun (n, h) -> Hashtbl.replace stored_hash n h) stored;
  let current : (string, unit) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun d -> Hashtbl.replace current d.name ()) defs;
  let changed =
    List.filter_map
      (fun d ->
         match Hashtbl.find_opt stored_hash d.name with
         | Some h when h = d.hash -> None
         | _ -> Some d.name)
      defs
  in
  let deleted =
    let seen : (string, unit) Hashtbl.t = Hashtbl.create 16 in
    List.filter_map
      (fun (n, _) ->
         if Hashtbl.mem current n || Hashtbl.mem seen n then None
         else begin
           Hashtbl.replace seen n ();
           Some n
         end)
      stored
  in
  let dependents : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun e ->
       let cur =
         try Hashtbl.find dependents e.dst with Not_found -> []
       in
       if not (List.mem e.src cur) then
         Hashtbl.replace dependents e.dst (e.src :: cur))
    (stored_edges @ edges);
  let visited : (string, unit) Hashtbl.t = Hashtbl.create 64 in
  let queue = Queue.create () in
  List.iter
    (fun n ->
       if not (Hashtbl.mem visited n) then begin
         Hashtbl.replace visited n ();
         Queue.add n queue
       end)
    (changed @ deleted);
  while not (Queue.is_empty queue) do
    let n = Queue.pop queue in
    let deps = try Hashtbl.find dependents n with Not_found -> [] in
    List.iter
      (fun src ->
         if not (Hashtbl.mem visited src) then begin
           Hashtbl.replace visited src ();
           Queue.add src queue
         end)
      deps
  done;
  let closure, reused =
    List.partition (fun d -> Hashtbl.mem visited d.name) defs
  in
  { defs; edges; changed; deleted;
    closure = List.map (fun d -> d.name) closure;
    reused = List.map (fun d -> d.name) reused }

(* ---------- layer 2a: SA section renumbering ----------
   Verified 2026-12-24 against sla_lower.ml at this head:
   [lower_program] emits functions in declaration order into one
   buffer, then generated helpers/externs/string consts as a tail.
   The name counters are program-global and never reset per
   function: [fresh_reg] -> [sla_t<N>], [fresh_label] ->
   [L_SLA_<TAG>_<N>], [string_const] -> [SLA_STR_<N>] (numbered
   by first-use order), macro expansion ->
   [__sla_macro<N>_<name>] ([N] 1-based, one per renamed
   binding).  Local/parameter homes share the register
   counter as [<name>_<N>] (so a macro local is
   [__sla_macro<N>_<name>_<reg>]); step 23 audit found the
   suffix was neither shifted nor spanned, which both
   false-rejected macro bodies (audit assumed [N] 0-based)
   and silently mis-spliced plain locals.  Bare tokens
   ending [_\d+] therefore shift/span as registers, except
   [@]-prefixed names (functions/helpers), [L_SLA_<TAG>_<N>]
   labels and exact [SLA_STR_<N>] consts (step 24: [L_x_<reg>]
   homes and prefix-named [sla_t_<reg>]/[SLA_STR_x_<reg>]
   homes are registers too; [closure_<name>_<reg>] is
   allocated but never emitted, so a closure binding at a
   section start leaves a reg gap the exact-continuation
   audit refuses -- safe fallback, not a splice); including
   the suffix in the span
   makes a stray bare [<type>_<N>] name break exact
   continuation and refuse instead of shifting wrongly.
   So a cached per-definition SA section is byte-reusable only
   after shifting those four families by the delta between the
   counter values at its original start and at its splice point.
   [shift_sa_section] is that pure shift: token-boundary matches
   only, quoted string contents untouched (a user string may
   literally contain [sla_t1]).  It does not by itself prove a
   splice correct: helper registration order, [need_*] extern
   flags and the string-const table are tail state the skeleton
   lowering must still reproduce, and any doubt falls back to
   whole-module lowering (layer 2b). *)

type counters = {
  reg : int;
  label : int;
  str_const : int;
  macro_ : int;
}

let zero_counters = { reg = 0; label = 0; str_const = 0; macro_ = 0 }

let shift_sa_section ~from ~into section =
  let d_reg = into.reg - from.reg in
  let d_label = into.label - from.label in
  let d_str = into.str_const - from.str_const in
  let d_macro = into.macro_ - from.macro_ in
  if d_reg = 0 && d_label = 0 && d_str = 0 && d_macro = 0 then section
  else begin
    let n = String.length section in
    let buf = Buffer.create (n + 64) in
    let is_digit c = c >= '0' && c <= '9' in
    let is_ident c =
      is_digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
      || c = '_'
    in
    (* trailing [_<digits>] of a token: (split, value) *)
    let trailing_num tok =
      let m = String.length tok in
      let k = ref m in
      while !k > 0 && is_digit tok.[!k - 1] do decr k done;
      if !k < m && !k > 1 && tok.[!k - 1] = '_' then
        Some (!k, int_of_string (String.sub tok !k (m - !k)))
      else None
    in
    let starts tok prefix =
      String.length tok >= String.length prefix
      && String.sub tok 0 (String.length prefix) = prefix
    in
    (* digits right after [prefix] in [tok]: (digits_end, value) *)
    let num_after tok prefix =
      let m = String.length prefix in
      if not (starts tok prefix) || String.length tok <= m
         || not (is_digit tok.[m])
      then None
      else begin
        let j = ref m in
        while !j < String.length tok && is_digit tok.[!j] do incr j done;
        Some (!j, int_of_string (String.sub tok m (!j - m)))
      end
    in
    let emit_token tok ~bare =
      let m = String.length tok in
      match num_after tok "__sla_macro" with
      | Some (j, v) when j < m && tok.[j] = '_' ->
          Buffer.add_string buf "__sla_macro";
          Buffer.add_string buf (string_of_int (v + d_macro));
          (match (bare, trailing_num tok) with
           | true, Some (k, suffix) when k > j + 1 ->
               Buffer.add_substring buf tok j (k - j);
               Buffer.add_string buf
                 (string_of_int (suffix + d_reg))
           | _ -> Buffer.add_substring buf tok j (m - j))
      | _ -> (
          match num_after tok "sla_t" with
          | Some (j, v) when j = m ->
              Buffer.add_string buf "sla_t";
              Buffer.add_string buf (string_of_int (v + d_reg))
          | _ -> (
              match num_after tok "SLA_STR_" with
              | Some (j, v) when j = m ->
                  Buffer.add_string buf "SLA_STR_";
                  Buffer.add_string buf
                    (string_of_int (v + d_str))
              | _ -> (
                  match starts tok "L_SLA_" with
                  | true -> (
                      match trailing_num tok with
                      | Some (k, v) when k > 7 ->
                          Buffer.add_substring buf tok 0 k;
                          Buffer.add_string buf
                            (string_of_int (v + d_label))
                      | _ -> Buffer.add_string buf tok)
                  | false -> (
                      match (bare, trailing_num tok) with
                      | true, Some (k, v) ->
                          Buffer.add_substring buf tok 0 k;
                          Buffer.add_string buf
                            (string_of_int (v + d_reg))
                      | _ -> Buffer.add_string buf tok))))
    in
    let is_alpha c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
    in
    let rec scan i =
      if i < n then begin
        let c = section.[i] in
        if c = '"' then begin
          (* copy quoted string verbatim, honouring backslash escapes *)
          let j = ref (i + 1) in
          while !j < n && section.[!j] <> '"' do
            if section.[!j] = '\\' then incr j;
            if !j < n then incr j
          done;
          let j = if !j < n then !j + 1 else !j in
          Buffer.add_substring buf section i (j - i);
          scan j
        end
        else if is_alpha c
                && not (i > 0 && is_ident section.[i - 1])
        then begin
          let j = ref i in
          while !j < n && is_ident section.[!j] do incr j done;
          emit_token (String.sub section i (!j - i))
            ~bare:(not (i > 0 && section.[i - 1] = '@'));
          scan !j
        end
        else begin
          Buffer.add_char buf c;
          scan (i + 1)
        end
      end
    in
    scan 0;
    Buffer.contents buf
  end

(* Layer 2b, first step: tail requirements of a cached SA section.

   [lower_program] emits, after all function bodies, tail state a
   spliced section silently depends on: generated helpers
   ([__sla_deepcopy_<T>]/[__sla_release_<T>]/[__sla_reldup_<T>]/
   [__sla_relelems_<e>]/[__sla_vcopy_<e>]/[__sla_move_<n>] and the
   fixed [__sla_str_eq]/[__sla_str_cmp]/[__sla_cstr_len]/
   [__sla_copy_bytes]/print helpers gated by [need_*] flags) and
   the [SLA_STR_<N>] string-const table.  Before a cached section
   can be spliced, the assembler must know exactly which tail
   symbols it references, in first-reference order (helper
   emission order in whole-module lowering is registration order,
   so order is part of byte identity, not a set).
   [tail_requirements] is that pure scan: token-boundary
   identifiers starting [__sla_] in call-target position
   (immediately preceded by [@]; bare [__sla_*] names are
   generated locals such as [__sla_place_old]/[__sla_opt_payload],
   verified on real output in layer 2b step 5, not helpers)
   (macro expansions
   [__sla_macro<N>_<name>] excluded: they are per-expansion body
   symbols, renumbered by [shift_sa_section], not tail helpers)
   plus [SLA_STR_<N>] consts, deduplicated keeping first
   occurrence, quoted strings untouched.  It proves nothing about
   helper bodies or flag-to-extern mapping; skeleton lowering
   (next step) must still reproduce those, any doubt falling back
   to whole-module lowering. *)

type tail_req = Helper of string | Str_const of int

let tail_requirements section =
  let n = String.length section in
  let is_digit c = c >= '0' && c <= '9' in
  let is_ident c =
    is_digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || c = '_'
  in
  let seen : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let acc = ref [] in
  let push key req =
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      acc := req :: !acc
    end
  in
  let starts prefix i =
    let m = String.length prefix in
    i + m <= n && String.sub section i m = prefix
  in
  let rec scan i =
    if i < n then begin
      let c = section.[i] in
      if c = '"' then begin
        let j = ref (i + 1) in
        while !j < n && section.[!j] <> '"' do
          if section.[!j] = '\\' then incr j;
          if !j < n then incr j
        done;
        scan (if !j < n then !j + 1 else !j)
      end
      else if is_ident c && not (i > 0 && is_ident section.[i - 1]) then begin
        let j = ref i in
        while !j < n && is_ident section.[!j] do incr j done;
        let tok = String.sub section i (!j - i) in
        if starts "SLA_STR_" i && !j > i + 8
           && String.for_all is_digit (String.sub tok 8 (!j - i - 8))
        then
          push tok (Str_const (int_of_string (String.sub tok 8 (!j - i - 8))))
        else if starts "__sla_" i && not (starts "__sla_macro" i)
                && !j > i + 6 && i > 0 && section.[i - 1] = '@'
        then push tok (Helper tok);
        scan !j
      end
      else scan (i + 1)
    end
  in
  scan 0;
  List.rev !acc

(* Layer 2b step 2: classify a tail requirement by where
   [Sla_lower.lower_program] emits its body.  Head helpers are
   gated by one [need_*] flag each (str_build covers its whole
   copy/len/write family; print_i64 also emits print_i64_mag);
   body helpers come from the copy/move/release fixpoints after
   the function bodies and are keyed by type/element/size.
   Methods ([__sla_m_<Type>_<name>], layer 2b step 5 on real
   output) are [Method_def]: user definition sections spliced
   with the closure (the layer-1 [Method] graph edge is what
   pulls the impl in), not tail state, so the plan neither
   emits nor falls back on them.  Anything else is
   [Unknown_helper]: skeleton lowering must fall back to
   whole-module lowering rather than guess.  Pure mapping only;
   it emits nothing and the default path is untouched. *)

type tail_class =
  | Head_flag of string (* need_* flag name in sla_lower ctx *)
  | Body_fixpoint of string (* family: deepcopy/vcopy/move/... *)
  | Method_def
  | Unknown_helper

let classify_helper h =
  match h with
  | "__sla_str_eq" -> Head_flag "need_str_eq_helper"
  | "__sla_cstr_len" -> Head_flag "need_cstr_len_helper"
  | "__sla_str_cmp" -> Head_flag "need_str_cmp_helper"
  | "__sla_print_u64" -> Head_flag "need_print_u64"
  | "__sla_print_i64" | "__sla_print_i64_mag" ->
      Head_flag "need_print_i64"
  | "__sla_print_bool" -> Head_flag "need_print_bool"
  | "__sla_copy_bytes" | "__sla_u64_len" | "__sla_i64_len"
  | "__sla_write_u64" | "__sla_write_i64" | "__sla_write_bool" ->
      Head_flag "need_str_build"
  | "__sla_vgrow" -> Body_fixpoint "vgrow"
  | h when String.length h > 8 && String.sub h 0 8 = "__sla_m_" ->
      Method_def
  | _ ->
      let families =
        [ ("__sla_deepcopy_", "deepcopy"); ("__sla_vcopy_", "vcopy");
          ("__sla_move_", "move"); ("__sla_release_", "release");
          ("__sla_relelems_", "relelems"); ("__sla_reldup_", "reldup") ]
      in
      let rec go = function
        | [] -> Unknown_helper
        | (prefix, fam) :: rest ->
            let m = String.length prefix in
            if String.length h > m && String.sub h 0 m = prefix
            then Body_fixpoint fam
            else go rest
      in
      go families

(* Flags a section needs, first-reference order, deduplicated;
   [None] when any helper is unknown (caller falls back). *)
let tail_head_flags section =
  let seen : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  let acc = ref [] in
  let unknown = ref false in
  List.iter
    (function
      | Str_const _ -> ()
      | Helper h -> (
          match classify_helper h with
          | Head_flag f ->
              if not (Hashtbl.mem seen f) then begin
                Hashtbl.add seen f ();
                acc := f :: !acc
              end
          | Body_fixpoint _ | Method_def -> ()
          | Unknown_helper -> unknown := true))
    (tail_requirements section);
  if !unknown then None else Some (List.rev !acc)

(* Layer 2b step 3: skeleton tail plan over spliced sections.

   Merges the tail requirements of every section being spliced
   into the order [Sla_lower.lower_program] actually emits:
   head externs (need_print_extern, then need_fmt_f64), the
   string-const table (registration order = ascending
   [SLA_STR_<N>]), head helpers in their fixed flag order
   (str_eq, cstr_len, str_cmp, print_u64, print_i64, print_bool,
   str_build), then body helpers by fixpoint family
   (deepcopy/vcopy alternating, move, vgrow, release/relelems
   alternating, reldup).  Two requirements are invisible to
   [tail_requirements] and recovered here by token scan: bodies
   call [sa_print_bytes]/[sa_fmt_f64_shortest_into] directly, and
   the print helpers themselves call [sa_print_bytes], so any
   print flag implies need_print_extern.  The format helpers also
   register const contents after all bodies, in digits/minus/
   true/false order ([implied_consts]); the skeleton must number
   them after the spliced sections' own consts.  Body-helper
   order inside a family is first-reference order across the
   sections: a plan, not proof -- registration during real
   lowering can interleave the alternating families differently,
   so byte identity still needs the skeleton rerun to confirm.
   Any unknown helper makes the whole plan [None]: fall back to
   whole-module lowering, never guess. *)

type tail_plan = {
  extern_flags : string list; (* head emission order *)
  head_flags : string list; (* fixed lower_program order *)
  body_helpers : (string * string list) list; (* family, helpers *)
  str_consts : int list; (* ascending, deduplicated *)
  implied_consts : string list; (* contents, registration order *)
}

let section_mentions section tok =
  let n = String.length section and m = String.length tok in
  let is_ident c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z') || c = '_'
  in
  let rec scan i =
    if i >= n then false
    else if section.[i] = '"' then begin
      let j = ref (i + 1) in
      while !j < n && section.[!j] <> '"' do
        if section.[!j] = '\\' then incr j;
        if !j < n then incr j
      done;
      scan (if !j < n then !j + 1 else !j)
    end
    (* layer2b-44: compare only at ident starts; the old
       form allocated a substring at every byte offset *)
    else if is_ident section.[i]
            && not (i > 0 && is_ident section.[i - 1])
            && i + m <= n && String.sub section i m = tok
            && not (i + m < n && is_ident section.[i + m])
    then true
    else scan (i + 1)
  in
  scan 0

(* layer2b-46: per-section scan memo for [skeleton_plan].
   The splice chain plans twice over nearly the same section
   set (prev partition audit, then final splice audit with
   one section replaced), and each plan rescanned every
   section for tail requirements plus both extern mentions.
   The scan is a pure function of the section text, so memoize
   it keyed by that text: bounded (cleared past 4096 entries,
   sections over 64KiB never cached).  Process-local and
   unlocked: the sla library runs no threads/domains today
   (no Thread/Domain use in lib/sla), so same-process
   concurrent compiles would need a lock added here first.
   Semantics unchanged: a hit returns exactly what a fresh
   scan computes. *)
let section_scan_cache :
    (string, tail_req list * bool * bool) Hashtbl.t =
  Hashtbl.create 256

let section_scan section =
  match Hashtbl.find_opt section_scan_cache section with
  | Some scan -> scan
  | None ->
      let scan =
        ( tail_requirements section,
          section_mentions section "sa_print_bytes",
          section_mentions section "sa_fmt_f64_shortest_into" )
      in
      if String.length section <= 65536 then begin
        if Hashtbl.length section_scan_cache > 4096 then
          Hashtbl.clear section_scan_cache;
        Hashtbl.replace section_scan_cache section scan
      end;
      scan

let skeleton_plan sections =
  let head_order =
    [ "need_str_eq_helper"; "need_cstr_len_helper";
      "need_str_cmp_helper"; "need_print_u64"; "need_print_i64";
      "need_print_bool"; "need_str_build" ]
  in
  let family_order =
    [ "deepcopy"; "vcopy"; "move"; "vgrow"; "release";
      "relelems"; "reldup" ]
  in
  let flags = Hashtbl.create 8 in
  let families : (string, string list ref) Hashtbl.t =
    Hashtbl.create 8
  in
  let seen_helper = Hashtbl.create 16 in
  let consts = Hashtbl.create 16 in
  let unknown = ref false in
  let scans = List.map section_scan sections in
  List.iter
    (fun (reqs, _, _) ->
       List.iter
         (function
           | Str_const k -> Hashtbl.replace consts k ()
           | Helper h ->
               if not (Hashtbl.mem seen_helper h) then begin
                 Hashtbl.add seen_helper h ();
                 match classify_helper h with
                 | Head_flag f -> Hashtbl.replace flags f ()
                 | Method_def -> ()
                 | Body_fixpoint fam ->
                     let cell =
                       match Hashtbl.find_opt families fam with
                       | Some c -> c
                       | None ->
                           let c = ref [] in
                           Hashtbl.add families fam c; c
                     in
                     cell := !cell @ [ h ]
                 | Unknown_helper -> unknown := true
               end)
         reqs)
    scans;
  if !unknown then None
  else begin
    let has f = Hashtbl.mem flags f in
    let print_helper =
      has "need_print_u64" || has "need_print_i64"
      || has "need_print_bool"
    in
    (* layer2b-44: one fold for both extern mentions,
       skipping tokens already found (was two full scans);
       layer2b-46: mentions come from the memoized scan *)
    let mentions_print, mentions_fmt =
      List.fold_left
        (fun (mp, mf) (_, sp, sf) -> (mp || sp, mf || sf))
        (false, false) scans
    in
    let extern_flags =
      (if print_helper || mentions_print
       then [ "need_print_extern" ] else [])
      @ (if mentions_fmt then [ "need_fmt_f64" ] else [])
    in
    let implied_consts =
      (if has "need_print_i64" || has "need_print_u64"
       then [ "0123456789" ] else [])
      @ (if has "need_print_i64" then [ "-" ] else [])
      @ (if has "need_print_bool" || has "need_str_build"
         then [ "true"; "false" ] else [])
    in
    Some
      { extern_flags;
        head_flags = List.filter has head_order;
        body_helpers =
          List.filter_map
            (fun fam ->
               match Hashtbl.find_opt families fam with
               | Some { contents = _ :: _ as hs } -> Some (fam, hs)
               | _ -> None)
            family_order;
        str_consts =
          Hashtbl.fold (fun k () acc -> k :: acc) consts []
          |> List.sort compare;
        implied_consts }
  end

(* Layer 2b step 4: split a whole [lower_program] output into
   top-level SA items and audit the skeleton plan against it.

   This is the differential oracle the splice needs before any
   replay: given only the user-function sections of a real
   whole-module lowering, [skeleton_plan] must predict exactly
   the externs, head helpers, body helpers and string consts
   the whole lowering actually emitted around them.  Any
   mismatch is a named reason to fall back, never a guess.
   Items partition the output byte-for-byte (preamble comment,
   then one item per column-0 [@] line up to the next).  Body
   helpers are compared grouped by family in appearance order,
   so the deepcopy/vcopy and release/relelems fixpoint
   interleavings do not by themselves count as mismatches; the
   interleaving itself is what a later replay must reproduce.
   Const audit: numbers contiguous from 1, every planned const
   present, and any const beyond the planned set must carry an
   implied content (digits/minus/true/false, possibly already
   registered by a body, hence possibly absent).  Externs
   (layer 2b step 5, real output): user [extern fn] declarations
   are emitted in the body stream in declaration order and are
   user sections, not tail; only the two generated names in
   head position (before any const/helper/function item) count
   against the plan.  A user declaration of [sa_print_bytes]
   suppresses the generated head extern in [lower_program]
   while the plan still flags it: that surfaces here as an
   extern mismatch and falls back.  Body helpers (step 5):
   helper bodies reference further helpers ([__sla_vcopy_W]
   calls [__sla_deepcopy_W], [__sla_relelems_W] calls
   [__sla_release_W]) that no user section mentions, so the
   audit closes the plan's seed helpers over the actual helper
   bodies present in the output before comparing; an actual
   helper outside that closure, a planned helper absent, or an
   unknown helper inside a helper body is a mismatch.  Body
   comparison is per-family set equality in fixed family
   order: within-family registration order is replay's job to
   reproduce, not something the seed plan predicts. *)

type sa_item_kind =
  | Sa_preamble
  | Sa_extern of string
  | Sa_const of int * string (* number, raw escaped content *)
  | Sa_head_helper of string (* helper name *)
  | Sa_body_helper of string * string (* family, helper name *)
  | Sa_func of string

type sa_item = { sa_kind : sa_item_kind; sa_text : string }

let classify_sa_item_text text =
  let line_end =
    match String.index_opt text '\n' with
    | Some i -> i | None -> String.length text
  in
  let line = String.sub text 0 line_end in
  let after prefix =
    let m = String.length prefix in
    if String.length line >= m && String.sub line 0 m = prefix
    then Some (String.sub line m (String.length line - m))
    else None
  in
  let ident s =
    let j = ref 0 in
    while !j < String.length s
          && (is_ident_char s.[!j] || s.[!j] = '.')
    do incr j done;
    String.sub s 0 !j
  in
  match after "@extern " with
  | Some rest -> Sa_extern (ident rest)
  | None -> (
      match after "@const SLA_STR_" with
      | Some rest ->
          let j = ref 0 in
          while !j < String.length rest
                && rest.[!j] >= '0' && rest.[!j] <= '9'
          do incr j done;
          let num = int_of_string (String.sub rest 0 !j) in
          let content =
            match String.index_opt rest '"' with
            | Some q -> (
                match String.rindex_opt rest '"' with
                | Some r when r > q ->
                    String.sub rest (q + 1) (r - q - 1)
                | _ -> "")
            | None -> ""
          in
          (* generated string consts carry a literal [\x00]
             terminator suffix; the audit compares semantic
             content against implied consts (digits/true/false),
             so normalize it away here *)
          let content =
            let n = String.length content in
            if n >= 4 && String.sub content (n - 4) 4 = "\\x00"
            then String.sub content 0 (n - 4)
            else content
          in
          Sa_const (num, content)
      | None -> (
          match after "@" with
          | Some rest ->
              let name = ident rest in
              if String.length name > 6
                 && String.sub name 0 6 = "__sla_"
              then
                match classify_helper name with
                | Head_flag _ -> Sa_head_helper name
                | Body_fixpoint fam -> Sa_body_helper (fam, name)
                | Method_def | Unknown_helper -> Sa_func name
              else Sa_func name
          | None -> Sa_preamble))

let split_sa_output out =
  let n = String.length out in
  let starts = ref [] in
  let rec scan i =
    if i < n then begin
      if out.[i] = '@' && (i = 0 || out.[i - 1] = '\n') then
        starts := i :: !starts;
      scan (i + 1)
    end
  in
  scan 0;
  let starts = List.rev !starts in
  (* layer2b-44: linear bounds (was List.nth_opt per item,
     O(items^2) on many-def outputs) *)
  let rec pair_bounds = function
    | [] -> []
    | [ s ] -> [ (s, n) ]
    | s :: (e :: _ as rest) -> (s, e) :: pair_bounds rest
  in
  let bounds =
    (match starts with [] -> [ (0, n) ] | s :: _ -> [ (0, s) ])
    @ pair_bounds starts
  in
  List.filter_map
    (fun (a, b) ->
       if b <= a then None
       else
         let text = String.sub out a (b - a) in
         Some { sa_kind = classify_sa_item_text text; sa_text = text })
    bounds

(* [] = plan reproduces the emitted tail; otherwise one named
   mismatch per divergence, in extern/head/body/const order. *)
(* layer2b-45: items form so callers that already split the
   output audit without re-splitting the whole text. *)
let audit_skeleton_plan_items items =
  let user_sections =
    List.filter_map
      (fun it ->
         match it.sa_kind with Sa_func _ -> Some it.sa_text | _ -> None)
      items
  in
  match skeleton_plan user_sections with
  | None -> [ "plan:unknown-helper" ]
  | Some plan ->
      let mismatches = ref [] in
      let note s = mismatches := s :: !mismatches in
      (* transitive closure of seed body helpers over the
         actual helper bodies in this output *)
      let helper_text : (string, string) Hashtbl.t = Hashtbl.create 16 in
      List.iter
        (fun it ->
           match it.sa_kind with
           | Sa_body_helper (_, h) ->
               Hashtbl.replace helper_text h it.sa_text
           | _ -> ())
        items;
      let closure_body : (string, string) Hashtbl.t = Hashtbl.create 16 in
      let closure_head = Hashtbl.create 8 in
      List.iter (fun f -> Hashtbl.replace closure_head f ()) plan.head_flags;
      let closure_consts = Hashtbl.create 16 in
      List.iter (fun k -> Hashtbl.replace closure_consts k ()) plan.str_consts;
      let work = Queue.create () in
      List.iter
        (fun (fam, hs) ->
           List.iter
             (fun h ->
                if not (Hashtbl.mem closure_body h) then begin
                  Hashtbl.add closure_body h fam;
                  Queue.add h work
                end)
             hs)
        plan.body_helpers;
      while not (Queue.is_empty work) do
        let h = Queue.pop work in
        match Hashtbl.find_opt helper_text h with
        | None -> () (* planned-but-absent: body compare reports it *)
        | Some text ->
            List.iter
              (function
                | Str_const k -> Hashtbl.replace closure_consts k ()
                | Helper h2 -> (
                    match classify_helper h2 with
                    | Head_flag f -> Hashtbl.replace closure_head f ()
                    | Method_def -> ()
                    | Body_fixpoint fam ->
                        if not (Hashtbl.mem closure_body h2) then begin
                          Hashtbl.add closure_body h2 fam;
                          Queue.add h2 work
                        end
                    | Unknown_helper ->
                        note ("body:unknown-in-helper " ^ h2)))
              (tail_requirements text)
      done;
      let head_order =
        [ "need_str_eq_helper"; "need_cstr_len_helper";
          "need_str_cmp_helper"; "need_print_u64"; "need_print_i64";
          "need_print_bool"; "need_str_build" ]
      in
      let expected_head =
        List.filter (fun f -> Hashtbl.mem closure_head f) head_order
      in
      let expected_externs =
        let print_helper =
          List.exists
            (fun f -> Hashtbl.mem closure_head f)
            [ "need_print_u64"; "need_print_i64"; "need_print_bool" ]
        in
        if print_helper
           && not (List.mem "need_print_extern" plan.extern_flags)
        then "need_print_extern" :: plan.extern_flags
        else plan.extern_flags
      in
      let family_order =
        [ "deepcopy"; "vcopy"; "move"; "vgrow"; "release";
          "relelems"; "reldup" ]
      in
      let group_body pairs =
        List.filter_map
          (fun fam ->
             let hs =
               List.filter_map
                 (fun (f, h) -> if f = fam then Some h else None)
                 pairs
               |> List.sort compare
             in
             if hs = [] then None else Some (fam, hs))
          family_order
      in
      let expected_body =
        group_body
          (Hashtbl.fold (fun h fam acc -> (fam, h) :: acc) closure_body [])
      in
      let actual_externs =
        let rec go = function
          | [] -> []
          | it :: rest -> (
              match it.sa_kind with
              | Sa_preamble -> go rest
              | Sa_extern "sa_print_bytes" ->
                  "need_print_extern" :: go rest
              | Sa_extern "sa_fmt_f64_shortest_into" ->
                  "need_fmt_f64" :: go rest
              | Sa_extern _ -> go rest
              | _ -> [])
        in
        go items
      in
      if actual_externs <> expected_externs then
        note
          (Printf.sprintf "externs:plan=[%s] actual=[%s]"
             (String.concat "," expected_externs)
             (String.concat "," actual_externs));
      let actual_head =
        let seen = Hashtbl.create 8 in
        List.filter_map
          (fun it ->
             match it.sa_kind with
             | Sa_head_helper h -> (
                 match classify_helper h with
                 | Head_flag f when not (Hashtbl.mem seen f) ->
                     Hashtbl.add seen f (); Some f
                 | _ -> None)
             | _ -> None)
          items
      in
      if actual_head <> expected_head then
        note
          (Printf.sprintf "head:plan=[%s] actual=[%s]"
             (String.concat "," expected_head)
             (String.concat "," actual_head));
      let actual_body =
        group_body
          (List.filter_map
             (fun it ->
                match it.sa_kind with
                | Sa_body_helper (fam, h) -> Some (fam, h)
                | _ -> None)
             items)
      in
      let show_body bs =
        String.concat ","
          (List.map (fun (f, hs) -> f ^ ":" ^ String.concat "+" hs) bs)
      in
      if actual_body <> expected_body then
        note
          (Printf.sprintf "body:plan=[%s] actual=[%s]"
             (show_body expected_body) (show_body actual_body));
      let actual_consts =
        List.filter_map
          (fun it ->
             match it.sa_kind with
             | Sa_const (k, c) -> Some (k, c) | _ -> None)
          items
      in
      let numbers = List.map fst actual_consts in
      let contiguous =
        numbers = List.init (List.length numbers) (fun i -> i + 1)
      in
      if not contiguous then
        note
          (Printf.sprintf "consts:noncontiguous=[%s]"
             (String.concat "," (List.map string_of_int numbers)));
      Hashtbl.iter
        (fun k () ->
           if not (List.mem k numbers) then
             note (Printf.sprintf "consts:planned-%d-missing" k))
        closure_consts;
      List.iter
        (fun (k, c) ->
           if not (Hashtbl.mem closure_consts k)
              && not (List.mem c plan.implied_consts)
           then
             note (Printf.sprintf "consts:extra-%d=%S" k c))
        actual_consts;
      List.rev !mismatches

let audit_skeleton_plan out =
  audit_skeleton_plan_items (split_sa_output out)

(* Layer 2b step 6: emission-order audit, the replay
   precondition.  [audit_skeleton_plan] proves the plan predicts
   WHICH tail items a whole lowering emitted; splice replay
   additionally needs WHERE each item sits, byte for byte.
   [Sla_lower.lower_program] emits head ^ body: preamble,
   generated externs (print, then fmt), the const table in
   registration (= ascending number) order, head helpers in
   fixed flag order (sub-helpers in their fixed in-flag order),
   then the body stream (user functions/methods/tests and user
   extern declarations in declaration order), then body helpers
   by fixpoint group: deepcopy/vcopy alternating, move, vgrow,
   release/relelems alternating, reldup.  Within an alternating
   group any interleaving is legal (registration order); a later
   group never precedes an earlier one.  Duplicate definition
   names are flagged: replaying them would duplicate a section.
   A user-declared [sa_print_bytes]/[sa_fmt_f64_shortest_into]
   sits in the body stream, not head position, so it surfaces
   here as an order mismatch and falls back, matching step 5.
   [] = order is exactly the canonical replay order. *)

(* (phase, sub-rank, label); phase order is emission order.
   Phase 4 (body stream) sub-rank is meaningless: declaration
   order is carried by relative item order, not by name.

   Layer 2b step 62: profile of the remaining ~0.00165 s/rep
   400-def successive chain (htch-runtime, 299 reps) put
   [splice_cached] first (~0.00051), inside it
   [reassemble_canonical_items] (~0.00030), inside that the
   stable sort whose comparator recomputed [sa_item_rank] --
   label string allocation included -- on both items of
   every comparison (~0.00015).  The rank pair below is the
   single source for (phase, sub-rank); [sa_item_rank] adds
   the label, which only audit mismatch messages read, so
   the sort decorates each item with its pair once and the
   order audit builds labels only when noting a mismatch.
   Key values, comparator, stability and messages are
   unchanged, so reassembly output is byte-identical. *)
let sa_item_rank_pair = function
  | Sa_preamble -> (0, 0)
  | Sa_extern "sa_print_bytes" -> (1, 0)
  | Sa_extern "sa_fmt_f64_shortest_into" -> (1, 1)
  (* heap release injection emits this generated extern in
     head position, after print/fmt and before the consts *)
  | Sa_extern "sa_mem_free" -> (1, 2)
  | Sa_const (k, _) -> (2, k)
  | Sa_head_helper h ->
      let flag_rank = function
        | "need_str_eq_helper" -> 0
        | "need_cstr_len_helper" -> 1
        | "need_str_cmp_helper" -> 2
        | "need_print_u64" -> 3
        | "need_print_i64" -> 4
        | "need_print_bool" -> 5
        | "need_str_build" -> 6
        | _ -> 7
      in
      let sub_rank = function
        | "__sla_print_i64" -> 0
        | "__sla_print_i64_mag" -> 1
        | "__sla_copy_bytes" -> 0
        | "__sla_u64_len" -> 1
        | "__sla_i64_len" -> 2
        | "__sla_write_u64" -> 3
        | "__sla_write_i64" -> 4
        | "__sla_write_bool" -> 5
        | _ -> 0
      in
      (match classify_helper h with
       | Head_flag f -> (3, (flag_rank f * 10) + sub_rank h)
       | _ -> (3, 99))
  | Sa_extern _ -> (4, 0)
  | Sa_func _ -> (4, 0)
  | Sa_body_helper (fam, _) ->
      let group_rank = function
        | "deepcopy" | "vcopy" -> 0
        | "move" -> 1
        | "vgrow" -> 2
        | "release" | "relelems" -> 3
        | "reldup" -> 4
        | _ -> 5
      in
      (5, group_rank fam)

let sa_item_rank kind =
  let phase, sub = sa_item_rank_pair kind in
  let label =
    match kind with
    | Sa_preamble -> "preamble"
    | Sa_extern name -> "extern:" ^ name
    | Sa_const (k, _) -> Printf.sprintf "const:%d" k
    | Sa_head_helper h -> "head:" ^ h
    | Sa_func name -> "func:" ^ name
    | Sa_body_helper (_, h) -> "body:" ^ h
  in
  (phase, sub, label)

let audit_sa_order_items items =
  let mismatches = ref [] in
  let note s = mismatches := s :: !mismatches in
  let seen = Hashtbl.create 16 in
  let prev = ref None in
  List.iter
    (fun it ->
       let phase, sub = sa_item_rank_pair it.sa_kind in
       (match it.sa_kind with
        | Sa_preamble | Sa_const _ -> ()
        | Sa_extern name | Sa_func name | Sa_head_helper name
        | Sa_body_helper (_, name) ->
            if Hashtbl.mem seen name then
              note ("order:duplicate " ^ name)
            else Hashtbl.add seen name ());
       (match !prev with
        | Some (pphase, psub, pkind)
          when phase < pphase
               || (phase = pphase && phase <> 4 && sub <= psub
                   && not (phase = 5 && sub = psub)) ->
            let _, _, label = sa_item_rank it.sa_kind in
            let _, _, plabel = sa_item_rank pkind in
            note
              (Printf.sprintf "order:%s after %s" label plabel)
        | _ -> ());
       prev := Some (phase, sub, it.sa_kind))
    items;
  List.rev !mismatches

let audit_sa_order out = audit_sa_order_items (split_sa_output out)

(* Layer 2b step 7: canonical replay reassembly.  Cached
   sections arrive grouped by provenance (reused body sections,
   regenerated tail), not in emission order.  A stable sort by
   (phase, sub-rank) restores emission order while preserving
   the two orders rank cannot encode: body-stream declaration
   order (phase 4, sub-rank forced equal) and registration
   order inside an alternating body-helper group (phase 5,
   sub-rank is the group).  Callers must therefore supply
   phase-4 items in declaration order and same-group helpers
   in registration order; everything else may arrive shuffled.
   The result is accepted only if it passes [audit_sa_order]
   (no duplicates, canonical order) and carries at most one
   preamble; otherwise [None] and the caller falls back to a
   whole lowering.  On audit-clean input whose phase-4 and
   same-group relative orders match the original emission,
   the result is byte-identical to that emission. *)
(* An item list is split-stable when re-splitting its
   concatenation provably yields the same items: every item
   alone splits to itself, every non-first item starts with
   [@] (all kinds but preamble do; a preamble sorts first),
   and every non-last item ends with a newline so the next
   [@] sits at a line start.  Only then may audits run on
   the items instead of re-splitting the whole output;
   anything else keeps the original whole-text audit. *)
(* Layer 2b step 60: in-process memo for the per-item
   split-stability verdict below, same shape as the step-59
   body-item memo.  Profiling the 400-def chain (step 59
   evidence follow-up): cur-source parse is ~61% of a rep
   and is new text each round, but [reassemble_canonical]
   also re-proved split-stability of all 400 items on every
   splice -- a header classification plus a char-by-char
   scan of each section -- although successive splices
   present 399 unchanged sections.  The verdict is a pure
   function of the exact item text (its classified kind and
   whether any interior line starts with [@]); the claimed
   kind is still compared per item, so a wrong-kind claim
   stays rejected on a memo hit.  Rejections are memoized
   too; the table clears wholesale past 8192 entries.  A
   one-shot process or a changed section computes exactly
   as step 59. *)
let split_stable_memo : (string, sa_item_kind * bool) Hashtbl.t =
  Hashtbl.create 1024

let split_stable_single it =
  let text = it.sa_text in
  let n = String.length text in
  if n = 0 then false
  else
    let kind, scan_ok =
      match Hashtbl.find_opt split_stable_memo text with
      | Some verdict -> verdict
      | None ->
          let rec scan i =
            i + 1 >= n
            || not (text.[i] = '\n' && text.[i + 1] = '@')
               && scan (i + 1)
          in
          let verdict = (classify_sa_item_text text, scan 0) in
          if Hashtbl.length split_stable_memo >= 8192 then
            Hashtbl.clear split_stable_memo;
          Hashtbl.replace split_stable_memo text verdict;
          verdict
    in
    scan_ok && kind = it.sa_kind

let split_stable items =
  (* allocation-free form of [split_sa_output text = [it]]:
     non-empty, no line-start [@] inside, first line
     classifies to the claimed kind *)
  let single = split_stable_single in
  let rec go first = function
    | [] -> true
    | [ it ] ->
        single it
        && (first || it.sa_text.[0] = '@')
    | it :: rest ->
        single it
        && (first || it.sa_text.[0] = '@')
        && it.sa_text.[String.length it.sa_text - 1] = '\n'
        && go false rest
  in
  go true items

(* [Some (out, Some sorted)] when split-stable, so the
   caller may audit [sorted] in place of [out];
   [Some (out, None)] when accepted via the whole-text
   audit; [None] when refused. *)
let reassemble_canonical_items items =
  let preambles =
    List.fold_left
      (fun acc it ->
         match it.sa_kind with Sa_preamble -> acc + 1 | _ -> acc)
      0 items
  in
  if preambles > 1 then None
  else
    let key it =
      let phase, sub = sa_item_rank_pair it.sa_kind in
      (phase, if phase = 4 then 0 else sub)
    in
    (* step 62: decorate-sort-undecorate; same keys, same
       comparator, stable for equal keys as before *)
    let sorted =
      List.map snd
        (List.stable_sort
           (fun (ka, _) (kb, _) -> compare ka kb)
           (List.map (fun it -> (key it, it)) items))
    in
    let out = String.concat "" (List.map (fun it -> it.sa_text) sorted) in
    if split_stable sorted then
      if audit_sa_order_items sorted = [] then Some (out, Some sorted)
      else None
    else if audit_sa_order out = [] then Some (out, None)
    else None

let reassemble_canonical items =
  match reassemble_canonical_items items with
  | Some (out, _) -> Some out
  | None -> None

(* Layer 2b step 8: cached-section supply splice, the assembly
   entry.  [partition_sa_output] is the extraction side: a whole
   lowering that passes both audits splits into reusable body
   sections (user functions/methods/tests and user extern
   declarations, declaration order) and regenerated tail items
   (preamble, generated externs, consts, head/body helpers).
   [splice_cached] is the supply side: body sections reused
   from cache (declaration order) plus a freshly regenerated
   tail (same-group body helpers in registration order, other
   items in any order) reassemble canonically, and the result
   is accepted only if [audit_skeleton_plan] still predicts
   exactly that tail from those bodies.  A body section that
   is not exactly one user item, a tail carrying a user item,
   a generated extern smuggled into the body supply, an empty
   body, duplicates, or a tail the bodies do not predict
   (missing/extra helper or const) all yield [None]: fall back
   to a whole lowering, never guess. *)

let generated_extern = function
  | "sa_print_bytes" | "sa_fmt_f64_shortest_into" -> true
  | _ -> false

(* Layer 2b step 53: in-process partition memo, same shape
   as the step-52 proof memo.  Successive compiles present
   last round's spliced output as this round's [prev_out],
   and [partition_sa_output] re-split and re-audited all of
   it.  Keep the two most recent partitions keyed by exact
   output text; a splice whose reassembly was split-stable
   already holds items that are exactly [split_sa_output]
   of its result with both audits clean, so it primes the
   memo for the next round at no extra scan.  A miss, a
   non-split-stable splice, or a one-shot process behaves
   exactly as step 52.  Stored body/tail are immutable. *)
let classify_partition items =
  let body = ref [] and tail = ref [] in
  List.iter
    (fun it ->
       match it.sa_kind with
       | Sa_func _ -> body := it.sa_text :: !body
       | Sa_extern name when not (generated_extern name) ->
           body := it.sa_text :: !body
       | _ -> tail := it :: !tail)
    items;
  (List.rev !body, List.rev !tail)

let partition_memo : (string * (string list * sa_item list)) list ref =
  ref []

let partition_memo_store out partition =
  partition_memo :=
    (out, partition)
    :: (match
          List.filter (fun (o, _) -> o <> out) !partition_memo
        with
        | first :: _ -> [ first ]
        | [] -> [])

let partition_sa_output out =
  match
    List.find_opt (fun (o, _) -> o = out) !partition_memo
  with
  | Some (_, partition) -> Some partition
  | None ->
      (* layer2b-45: one split feeds both audits and the
         body/tail partition (was three whole-output splits) *)
      let items = split_sa_output out in
      if audit_sa_order_items items <> []
         || audit_skeleton_plan_items items <> []
      then None
      else
        let partition = classify_partition items in
        partition_memo_store out partition;
        Some partition

(* Layer 2b step 55: single-item fast path for the
   per-section split in [splice_cached] (400 splits per
   splice on the 400-def chain).  [split_sa_output section]
   is a singleton exactly when [section] is non-empty,
   starts with [@] and contains no further column-0 [@]:
   a leading non-[@] yields a preamble item (rejected, or
   a second item follows), an interior column-0 [@] yields
   a second item, and the empty section splits to [].
   The singleton's text is [section] itself, so classify
   the header directly -- no starts list, bounds, or
   [String.sub] copy of the section.  Acceptance (user
   func, or non-generated extern) is unchanged. *)
let body_item_of_section_uncached section =
  let n = String.length section in
  if n = 0 || section.[0] <> '@' then None
  else
    let rec scan i =
      i >= n
      || (not (section.[i] = '@' && section.[i - 1] = '\n')
          && scan (i + 1))
    in
    if not (scan 1) then None
    else
      match classify_sa_item_text section with
      | Sa_func _ as kind -> Some { sa_kind = kind; sa_text = section }
      | Sa_extern name as kind when not (generated_extern name) ->
          Some { sa_kind = kind; sa_text = section }
      | _ -> None

(* Layer 2b step 59: in-process memo for the per-section
   classification above, same shape as the step-54 span
   memo.  [splice_cached] re-scanned every body section
   character by character (400 sections on the chain) plus
   its header classification on every splice, although
   successive splices present 399 unchanged sections.
   The classification is a pure function of the exact
   section text and the stored item is immutable, so
   memoize it (rejections included); the table clears
   wholesale past 8192 entries.  A one-shot process or a
   changed section computes exactly as step 58. *)
let body_item_memo : (string, sa_item option) Hashtbl.t =
  Hashtbl.create 1024

let body_item_of_section section =
  match Hashtbl.find_opt body_item_memo section with
  | Some item -> item
  | None ->
      let item = body_item_of_section_uncached section in
      if Hashtbl.length body_item_memo >= 8192 then
        Hashtbl.clear body_item_memo;
      Hashtbl.replace body_item_memo section item;
      item

(* AX verify skip: outputs whose partition body already
   passed [audit_counter_order] (primed by [splice_changed]
   below, whose two audits establish exactly that for the
   body it supplies).  Successive compiles present last
   round's spliced output as [prev_out] and re-audited its
   400 sections; keyed by exact output text, two entries,
   same shape as the step-53 partition memo.  A miss is
   just the old audit. *)
let counter_clean_memo : string list ref = ref []

let counter_clean_primed out =
  List.exists (fun o -> o = out) !counter_clean_memo

let counter_clean_prime out =
  counter_clean_memo :=
    out
    :: (match
          List.filter (fun o -> o <> out) !counter_clean_memo
        with
        | first :: _ -> [ first ]
        | [] -> [])

let splice_cached_gen ~counter_clean ~body ~tail =
  let body_items = List.map body_item_of_section body in
  let tail_ok =
    List.for_all
      (fun it ->
         match it.sa_kind with
         | Sa_preamble | Sa_const _ | Sa_head_helper _
         | Sa_body_helper _ -> true
         | Sa_extern name -> generated_extern name
         | Sa_func _ -> false)
      tail
  in
  if body = [] || not tail_ok
     || List.exists (fun it -> it = None) body_items
  then None
  else
    match
      reassemble_canonical_items
        (List.filter_map (fun it -> it) body_items @ tail)
    with
    | Some (out, Some sorted)
      when audit_skeleton_plan_items sorted = [] ->
        (* split-stable: [sorted] is [split_sa_output out]
           and both audits are clean, so this partition is
           exactly what [partition_sa_output out] returns;
           prime the step-53 memo for the next round *)
        let partition = classify_partition sorted in
        partition_memo_store out partition;
        (* AX: prime the counter verdict only when the
           partition body is exactly the audited [body]
           list, so the next round's audit of that body
           is the verdict already established here *)
        if counter_clean && fst partition = body then
          counter_clean_prime out;
        Some out
    | Some (out, None) when audit_skeleton_plan out = [] -> Some out
    | _ -> None

let splice_cached ~body ~tail =
  splice_cached_gen ~counter_clean:false ~body ~tail

(* Layer 2b step 9: counter order of cached body sections.
   To splice a freshly lowered changed definition between
   cached bodies, [shift_sa_section] needs a per-family delta.
   Exact counter starts are NOT recoverable from emitted text
   (verified on the real corpus at this head): lowering
   allocates [sla_t<N>] / [L_SLA_<TAG>_<N>] names it never
   emits, so a section's values have internal gaps and a
   label sequence can jump between sections (labels 3..11
   allocated, nowhere emitted, next body starting at 12).
   What the corpus does satisfy, and [audit_counter_order]
   checks, is: register and macro sections continue exactly
   (next section's minimum is the previous maximum + 1;
   the first register minimum may exceed 1), label sections
   are strictly increasing (gaps allowed), and string consts
   are introduced contiguously from [SLA_STR_1] in section
   order with later sections free to reference earlier ones.
   [sla_t]/[L_SLA_]/[SLA_STR_] are 1-based and
   [__sla_macro<N>_] 1-based in sla_lower.ml (step 23:
   [macro_counter] pre-increments, one [N] per renamed
   binding; the register span also counts bare
   [<name>_<reg>] local-home suffixes).  A spliced body
   must pass this audit on both sides of the changed section:
   a wrong register/macro delta breaks exact continuation
   against a neighbour, and a changed section whose span
   width differs from the whole lowering's breaks the
   far-side continuation.  [counter_align_delta] derives the
   delta by aligning section minima (the allocations before
   the first emitted name are body-internal, so aligning
   minima aligns starts when the unchanged prefix is the
   same); string consts align only when both sections
   reference exactly the same const set, since a skeleton
   renumbers its table from 1 and references to consts
   introduced by earlier bodies cannot be mapped by delta.
   Anything else is [None] / a non-empty audit: fall back
   to a whole lowering, never guess an offset.  Quoted
   string contents are not counter references. *)

type counter_span = {
  span_reg : int list;
  span_label : int list;
  span_str : int list;
  span_macro : int list;
}

let compute_section_counter_span section =
  let n = String.length section in
  let is_digit c = c >= '0' && c <= '9' in
  let is_ident c =
    is_digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || c = '_'
  in
  let regs = ref [] and labels = ref [] in
  let strs = ref [] and macros = ref [] in
  let digits_from tok i =
    let m = String.length tok in
    let j = ref i in
    while !j < m && is_digit tok.[!j] do incr j done;
    if !j = i then None
    else Some (!j, int_of_string (String.sub tok i (!j - i)))
  in
  let classify tok ~bare =
    let m = String.length tok in
    (* digit-led tokens are numeric literals, never homes *)
    if m = 0 || is_digit tok.[0] then ()
    else begin
    let starts prefix =
      m >= String.length prefix
      && String.sub tok 0 (String.length prefix) = prefix
    in
    let trailing_num () =
      let k = ref m in
      while !k > 0 && is_digit tok.[!k - 1] do decr k done;
      if !k < m && !k > 1 && tok.[!k - 1] = '_' then
        Some (!k, int_of_string (String.sub tok !k (m - !k)))
      else None
    in
    (* Step 24: prefix families match only their exact
       counter shape; anything else bare with a trailing
       [_<digits>] is a local home and falls through --
       [L_x_<reg>] / [L_i_slot_<reg>] (only [L_SLA_<TAG>_<N>]
       and suffix-less [L_ENTRY] are labels), [sla_t_<reg>]
       and [SLA_STR_x_<reg>] homes of prefix-named locals.
       Excluding [L_*] wholesale silently mis-spliced [L_]
       locals (shift skipped them, span never saw them);
       swallowing [sla_t]/[SLA_STR_] prefixes in the span
       while shift moved their suffix false-rejected. *)
    let home () =
      if bare then
        match trailing_num () with
        | Some (_, v) -> regs := v :: !regs
        | None -> ()
    in
    match digits_from tok 5 with
    | Some (j, v) when starts "sla_t" && j = m ->
        regs := v :: !regs
    | _ -> (
        match digits_from tok 8 with
        | Some (j, v) when starts "SLA_STR_" && j = m ->
            strs := v :: !strs
        | _ -> (
            match digits_from tok 11 with
            | Some (j, v)
              when starts "__sla_macro" && j < m && tok.[j] = '_' ->
                macros := v :: !macros;
                (* macro local home [<name>_<reg>] suffix *)
                (match (bare, trailing_num ()) with
                 | true, Some (k, suffix) when k > j + 1 ->
                     regs := suffix :: !regs
                 | _ -> ())
            | _ ->
                if starts "L_SLA_" && m > 6 then begin
                  let k = ref m in
                  while !k > 6 && is_digit tok.[!k - 1] do
                    decr k
                  done;
                  if !k < m && !k > 7 && tok.[!k - 1] = '_' then
                    labels :=
                      int_of_string (String.sub tok !k (m - !k))
                      :: !labels
                  else home ()
                end
                else home ()))
    end
  in
  let rec scan i =
    if i < n then begin
      let c = section.[i] in
      if c = '"' then begin
        let j = ref (i + 1) in
        while !j < n && section.[!j] <> '"' do
          if section.[!j] = '\\' then incr j;
          if !j < n then incr j
        done;
        scan (if !j < n then !j + 1 else !j)
      end
      else if is_ident c && not (i > 0 && is_ident section.[i - 1])
      then begin
        let j = ref i in
        while !j < n && is_ident section.[!j] do incr j done;
        classify (String.sub section i (!j - i))
          ~bare:(not (i > 0 && section.[i - 1] = '@'));
        scan !j
      end
      else scan (i + 1)
    end
  in
  scan 0;
  let uniq xs = List.sort_uniq compare xs in
  { span_reg = uniq !regs; span_label = uniq !labels;
    span_str = uniq !strs; span_macro = uniq !macros }

(* Layer 2b step 54: in-process counter-span memo keyed by
   exact section text.  [splice_changed] audits the whole
   body twice (before and after replacing one section), so
   399 of 400 sections were re-scanned token by token, and
   [counter_align_delta] rescanned the cached section a
   third time.  Spans are pure functions of the text and
   immutable, so memoize them; the table clears wholesale
   past 8192 entries rather than growing without bound in a
   long-lived process.  A one-shot process or a changed
   section computes exactly as step 53. *)
let counter_span_memo : (string, counter_span) Hashtbl.t =
  Hashtbl.create 1024

let section_counter_span section =
  match Hashtbl.find_opt counter_span_memo section with
  | Some span -> span
  | None ->
      let span = compute_section_counter_span section in
      if Hashtbl.length counter_span_memo >= 8192 then
        Hashtbl.clear counter_span_memo;
      Hashtbl.replace counter_span_memo section span;
      span

let audit_counter_order body =
  let problems = ref [] in
  let prev_reg = ref None and prev_label = ref None in
  let prev_macro = ref None and str_max = ref 0 in
  let bounds = function
    | [] -> None
    | v :: rest ->
        Some (v, List.fold_left max v rest)
  in
  List.iteri
    (fun i section ->
       let span = section_counter_span section in
       let exact name prev values =
         match bounds values with
         | None -> ()
         | Some (lo, hi) ->
             (match !prev with
              | None when name = "macro" && lo <> 1 ->
                  problems :=
                    Printf.sprintf
                      "body %d: macro starts at %d, not 1" i lo
                    :: !problems
              | Some p when lo <> p + 1 ->
                  problems :=
                    Printf.sprintf
                      "body %d: %s starts at %d, previous max %d"
                      i name lo p
                    :: !problems
              | _ -> ());
             prev := Some hi
       in
       exact "reg" prev_reg span.span_reg;
       exact "macro" prev_macro span.span_macro;
       (match bounds span.span_label with
        | None -> ()
        | Some (lo, hi) ->
            (match !prev_label with
             | Some p when lo <= p ->
                 problems :=
                   Printf.sprintf
                     "body %d: label starts at %d, previous max %d"
                     i lo p
                   :: !problems
             | _ -> ());
            prev_label := Some hi);
       List.iter
         (fun v ->
            if v = !str_max + 1 then incr str_max
            else if v > !str_max + 1 then
              problems :=
                Printf.sprintf
                  "body %d: SLA_STR_%d introduced after max %d"
                  i v !str_max
                :: !problems)
         span.span_str)
    body;
  List.rev !problems

let counter_align_delta ~cached ~fresh =
  let c = section_counter_span cached in
  let f = section_counter_span fresh in
  let align cvals fvals =
    match cvals, fvals with
    | [], [] -> Some 0
    | c0 :: _, f0 :: _ -> Some (c0 - f0)
    | _ -> None
  in
  match
    ( align c.span_reg f.span_reg,
      align c.span_label f.span_label,
      align c.span_macro f.span_macro )
  with
  | Some reg, Some label, Some macro_
    when c.span_str = f.span_str ->
      Some { reg; label; str_const = 0; macro_ }
  | _ -> None

(* Layer 2b step 10: splice one freshly lowered changed
   definition into the cached body, reusing the previous
   tail.  [fresh] is the skeleton lowering of just the
   changed definition (its counters start near their bases);
   [counter_align_delta] aligns it onto the cached section it
   replaces, [shift_sa_section] renumbers it, and the result
   must pass [audit_counter_order] against both neighbours
   (a changed span width breaks the far-side exact reg/macro
   continuation) before [splice_cached] reassembles it with
   the previous tail, whose own audit inside [splice_cached]
   rejects a tail the changed body no longer predicts.
   The previous body must itself audit clean, the index must
   be in range, and any doubt is [None]: fall back to a
   whole lowering, never guess.  This does not prove the
   fresh section equals the whole lowering's section for the
   changed definition; that byte-diff is the caller's
   differential until the skeleton lowering lands. *)
let splice_changed_gen ~counter_preverified ~body ~index
    ~fresh ~tail =
  if
    index < 0 || index >= List.length body
    || ((not counter_preverified)
        && audit_counter_order body <> [])
  then None
  else
    let cached = List.nth body index in
    match counter_align_delta ~cached ~fresh with
    | None -> None
    | Some delta ->
        let shifted =
          shift_sa_section ~from:zero_counters ~into:delta fresh
        in
        let body' =
          List.mapi
            (fun i section -> if i = index then shifted else section)
            body
        in
        (* Layer 2b step 58: skip the second whole-body audit
           when the shifted section's counter span is exactly
           the cached section's.  [audit_counter_order] reads
           only each section's span, in order, so with every
           other section unchanged and this span identical its
           verdict on [body'] is the clean verdict already
           established for [body]; re-auditing only re-hashed
           every unchanged section for the span memo.  Any
           span difference (a wider/narrower allocation, a
           moved label) keeps the full audit, so a far-side
           continuation break is still rejected exactly as
           before. *)
        if section_counter_span shifted
           <> section_counter_span cached
           && audit_counter_order body' <> []
        then None
        else
          (* AX: reaching here, [body'] counter-audits
             clean (preverified/audited [body] plus the
             step-58 span argument or the audit above);
             let [splice_cached] prime that verdict for
             the next round *)
          splice_cached_gen ~counter_clean:true ~body:body' ~tail

let splice_changed ~body ~index ~fresh ~tail =
  splice_changed_gen ~counter_preverified:false ~body ~index
    ~fresh ~tail

(* Layer 2b step 11: skeleton-lower one changed definition.
   The caller lowers just the changed definition as a
   single-definition program (self-contained definitions
   only: one whose body needs no other user definition,
   type or const from the module) and hands that whole
   lowering here as [fresh_out].  [fresh_section_of_single]
   accepts it only when it partitions cleanly and its body
   is exactly the one named user function; its tail is
   discarded, because the spliced result reuses the previous
   tail and [splice_changed]/[splice_cached] audit that tail
   against the new body -- a changed definition needing a
   helper or const the previous tail lacks is [None], never
   a guess.  [splice_single_changed] is the assembly entry:
   partition the previous whole lowering, locate the named
   body section, splice the fresh section into its slot.
   Byte identity against the new whole lowering is the
   caller's differential (proved in the probe on
   changed-constant pairs); known limits stay [None]:
   a fresh section referencing string consts under skeleton
   numbering that differs from its cached slot, a wider
   counter span breaking far-side continuation, or a tail
   the new body no longer predicts. *)

let fresh_section_of_single ~out ~name =
  match partition_sa_output out with
  | Some ([ section ], _) -> (
      match split_sa_output section with
      | [ { sa_kind = Sa_func n; _ } ] when n = name -> Some section
      | _ -> None)
  | _ -> None

(* Layer 2b step 63: locate the named body section through
   the step-59 memoized [body_item_of_section] instead of
   re-splitting every section up to the match (split scan +
   substring copies + header classification per section,
   ~0.00007 s/rep on the 400-def chain).  Equivalence:
   [split_sa_output section] is a singleton [Sa_func n]
   exactly when [section] is non-empty, starts with [@],
   has no interior line-start [@], and classifies as
   [Sa_func n] -- precisely the [Some { sa_kind = Sa_func n }]
   case of [body_item_of_section] (its other [Some] is a
   non-generated extern, never a func).  First match wins,
   as before; a changed section misses the memo and
   classifies exactly as step 62. *)
let body_index_of_func ~body ~name =
  let rec go i = function
    | [] -> None
    | section :: rest -> (
        match body_item_of_section section with
        | Some { sa_kind = Sa_func n; _ } when n = name -> Some i
        | _ -> go (i + 1) rest)
  in
  go 0 body

let splice_single_changed ~prev_out ~name ~fresh_out =
  match
    ( partition_sa_output prev_out,
      fresh_section_of_single ~out:fresh_out ~name )
  with
  | Some (body, tail), Some fresh -> (
      match body_index_of_func ~body ~name with
      | Some index -> splice_changed ~body ~index ~fresh ~tail
      | None -> None)
  | _ -> None

(* Layer 2b step 12: skeleton program for a changed
   definition that references its siblings.  Step 11 only
   lowered self-contained definitions; here the caller
   parses the new source and [skeleton_program] keeps every
   declaration the changed body may resolve against --
   structs, enums, consts, macros, imports verbatim, and
   each sibling function / impl method reduced to its
   signature ([is_proto], empty body) -- while the changed
   function keeps its real body.  Lowering that skeleton
   emits one [@extern] line per sibling plus the one real
   body; [fresh_section_of_skeleton] accepts exactly that
   shape and extracts the changed section, and
   [splice_skeleton_changed] splices it into the previous
   whole lowering through the step-10 audits.  Guards, all
   [None] (fall back to whole lowering, never guess): the
   changed name is absent, duplicated, already a prototype
   or generic, or any sibling function is generic
   (monomorphization could instantiate a body the skeleton
   no longer has).  [@test] declarations are dropped: they
   emit no body the changed definition can reference. *)
(* Layer 2b step 21: a lone changed [impl] section whose
   impl declares exactly one non-generic method splices like
   a changed function: the skeleton keeps that one method
   body, prototypes every other function/method, and the
   fresh SA section is the mangled [__sla_m_<Type>_<name>].
   Multi-method impls (which method changed is not named by
   the section), duplicate impls of one type ([impl:T#2]
   parses back to [T] and then fails the exactly-one check),
   generic/proto methods and generic siblings all refuse:
   whole fallback, never a guess. *)
let impl_target_of_name name =
  if String.length name > 5 && String.sub name 0 5 = "impl:" then
    let rest = String.sub name 5 (String.length name - 5) in
    let base =
      match String.index_opt rest '#' with
      | Some i -> String.sub rest 0 i
      | None -> rest
    in
    let base =
      match String.index_opt base '.' with
      | Some i -> String.sub base 0 i
      | None -> base
    in
    if base = "" then None else Some base
  else None

(* Layer 2b step 22: [impl:T.method] names the one changed
   method inside a multi-method impl, so detection (which
   holds both sources) can pinpoint it and the skeleton
   keeps only that method body.  Bare [impl:T] keeps the
   step-21 single-method rule. *)
let impl_method_of_name name =
  match impl_target_of_name name with
  | None -> None
  | Some _ -> (
      let rest = String.sub name 5 (String.length name - 5) in
      match String.index_opt rest '.' with
      | None -> None
      | Some i ->
          let m =
            String.sub rest (i + 1) (String.length rest - i - 1)
          in
          if m = "" then None else Some m)

(* Layer 2b step 49: referenced-only sibling prototypes.
   Step 47 profiled the 400-def splice: parse+skeleton-lower
   is 84% of splice cost, and lowering the skeleton (401
   decls, 399 of them empty protos) is nearly all of it --
   monomorphization walks every proto.  The changed body can
   only resolve against siblings it names, so keep a proto
   only for top-level functions named (over-approximately:
   every string in the changed body/signature and in const
   initialisers, which stay verbatim) and drop the rest;
   structs/enums/consts/imports and impls (proto-ised) stay
   verbatim as before.  Guards fall back to the full
   skeleton, never guess: a macro name colliding with a
   function/method name (step 74: macros themselves no
   longer block -- [collect_ref_names] walks every macro
   body, so expansion references are in [refs]; the
   collision guard keeps the duplicate-name error a
   whole lowering raises from being masked by dropping
   the colliding sibling),
   duplicate function/method names or a method mangling
   colliding with a function (dropping must not mask the
   duplicate error), a sibling signature carrying an exotic
   type (map/set/closure/iterator/type-variable/generic
   application: validation, key inference or instantiation
   side effects stay on the old path), or a function named
   like the allocation-proof sentinel macro (step 25/26
   appends that macro to the skeleton). *)
let collect_ref_names prog changed_body changed_sig_tys =
  let refs = Hashtbl.create 64 in
  let add n = Hashtbl.replace refs n () in
  let rec walk_ty = function
    | Sla_ast.Prim _ | Sla_ast.Raw_ptr -> ()
    | Sla_ast.Array_ty (t, _) | Sla_ast.Vec_ty t
    | Sla_ast.Iter_ty t | Sla_ast.Slice_ty t | Sla_ast.Ref_ty t | Sla_ast.Mut_ref_ty t
    | Sla_ast.Box_ty t | Sla_ast.Refcell_ty t
    | Sla_ast.Future_ty t | Sla_ast.Task_ty t -> walk_ty t
    | Sla_ast.Rc_ty (_, t) -> walk_ty t
    | Sla_ast.Struct_ty n | Sla_ast.Enum_ty n | Sla_ast.Ty_var n ->
        add n
    | Sla_ast.Map_ty _ | Sla_ast.Set_ty _ -> ()
    | Sla_ast.Closure_ty (ps, r) ->
        List.iter walk_ty ps;
        walk_ty r
    | Sla_ast.Generic_ty (n, args) ->
        add n;
        List.iter walk_ty args
  in
  let rec walk_expr (e : Sla_ast.expr) =
    match e.Sla_ast.edesc with
    | Sla_ast.Int_lit _ | Sla_ast.Float_lit _
    | Sla_ast.String_lit _ | Sla_ast.Bool_lit _
    | Sla_ast.None_ctor -> ()
    | Sla_ast.Ident n -> add n
    | Sla_ast.Call (n, args) ->
        add n;
        List.iter walk_expr args
    | Sla_ast.Generic_call (n, tys, args) ->
        add n;
        List.iter walk_ty tys;
        List.iter walk_expr args
    | Sla_ast.Binary (_, a, b) ->
        walk_expr a;
        walk_expr b
    | Sla_ast.Unary (_, a) | Sla_ast.Ref a | Sla_ast.Ref_mut a | Sla_ast.Borrow a
    | Sla_ast.Deref a | Sla_ast.Try a | Sla_ast.Await a | Sla_ast.Some_ctor a
    | Sla_ast.Ok_ctor a | Sla_ast.Err_ctor a -> walk_expr a
    | Sla_ast.If_expr (c, t, f) ->
        walk_expr c;
        walk_block t;
        (match f with Some b -> walk_block b | None -> ())
    | Sla_ast.Array_lit es -> List.iter walk_expr es
    | Sla_ast.Apply (callee, es) ->
        walk_expr callee;
        List.iter walk_expr es
    | Sla_ast.Array_repeat (a, _) -> walk_expr a
    | Sla_ast.Index (a, b) ->
        walk_expr a;
        walk_expr b
    | Sla_ast.Struct_lit (n, fields, base) ->
        add n;
        List.iter
          (fun (fname, fe) -> add fname; walk_expr fe)
          fields;
        (match base with Some b -> walk_expr b | None -> ())
    | Sla_ast.Generic_struct_lit (n, tys, fields, base) ->
        add n;
        List.iter walk_ty tys;
        List.iter
          (fun (fname, fe) -> add fname; walk_expr fe)
          fields;
        (match base with Some b -> walk_expr b | None -> ())
    | Sla_ast.Enum_lit (n, v, fields) ->
        add n;
        add v;
        List.iter
          (fun (fname, fe) -> add fname; walk_expr fe)
          fields
    | Sla_ast.Generic_enum_lit (n, tys, v, fields) ->
        add n;
        List.iter walk_ty tys;
        add v;
        List.iter
          (fun (fname, fe) -> add fname; walk_expr fe)
          fields
    | Sla_ast.Field (a, fname) ->
        add fname;
        walk_expr a
    | Sla_ast.Method_call (recv, mname, args) ->
        add mname;
        walk_expr recv;
        List.iter walk_expr args
    | Sla_ast.Assoc_call (tname, mname, args) ->
        add tname;
        add mname;
        List.iter walk_expr args
    | Sla_ast.Match_expr (scrut, arms) ->
        walk_expr scrut;
        List.iter
          (fun (arm : Sla_ast.match_arm) ->
             (match arm.Sla_ast.pat.Sla_ast.pdesc with
              | Sla_ast.PEnum (n, v, names) ->
                  add n;
                  add v;
                  List.iter add names
              | Sla_ast.PGenericEnum (n, tys, v, names) ->
                  add n;
                  List.iter walk_ty tys;
                  add v;
                  List.iter add names
              | Sla_ast.PSome names | Sla_ast.POk names
              | Sla_ast.PErr names -> List.iter add names
              | Sla_ast.PWildcard | Sla_ast.PNone -> ());
             (match arm.Sla_ast.guard with
              | Some g -> walk_expr g
              | None -> ());
             walk_block arm.Sla_ast.body)
          arms
    | Sla_ast.Switch_expr (scrut, cases) ->
        walk_expr scrut;
        List.iter
          (fun (case : Sla_ast.switch_case) ->
             (match case.Sla_ast.spat with
              | Sla_ast.SEnum (n, v) ->
                  add n;
                  add v
              | Sla_ast.SConst (n, _) -> add n
              | Sla_ast.SInt _ | Sla_ast.SBool _ | Sla_ast.SStr _
              | Sla_ast.SDefault -> ());
             walk_block case.Sla_ast.sbody)
          cases
    | Sla_ast.Cast (a, ty) ->
        walk_expr a;
        walk_ty ty
    | Sla_ast.Opt_chain (recv, _ph, template) ->
        walk_expr recv;
        walk_expr template
    | Sla_ast.Nullish (a, b) ->
        walk_expr a;
        walk_expr b
    | Sla_ast.Go_spawn (_, call) -> walk_expr call
    | Sla_ast.Unsafe_expr b -> walk_block b
    | Sla_ast.Closure (params, body) ->
        List.iter
          (fun (p : Sla_ast.closure_param) ->
             add p.Sla_ast.cpname;
             match p.Sla_ast.cpty with
             | Some ty -> walk_ty ty
             | None -> ())
          params;
        walk_expr body
  and walk_block (b : Sla_ast.block) =
    List.iter walk_stmt b.Sla_ast.stmts;
    match b.Sla_ast.tail with
    | Some e -> walk_expr e
    | None -> ()
  and walk_stmt (s : Sla_ast.stmt) =
    match s.Sla_ast.sdesc with
    | Sla_ast.Let (n, ty, e) | Sla_ast.Let_const (n, ty, e) ->
        add n;
        (match ty with Some t -> walk_ty t | None -> ());
        walk_expr e
    | Sla_ast.Place_assign (place, _, e)
    | Sla_ast.Nullish_assign (place, e) ->
        walk_expr place;
        walk_expr e
    | Sla_ast.Return (Some e) | Sla_ast.Expr_stmt e -> walk_expr e
    | Sla_ast.Return None | Sla_ast.Break | Sla_ast.Continue
    | Sla_ast.Handle_fails _ | Sla_ast.Using_stmt _ -> ()
    | Sla_ast.Defer e -> walk_expr e
    | Sla_ast.Block_stmt b | Sla_ast.Arena_block b -> walk_block b
    | Sla_ast.While (cond, b) ->
        walk_expr cond;
        walk_block b
    | Sla_ast.For (n, lo, hi, b) ->
        add n;
        walk_expr lo;
        walk_expr hi;
        walk_block b
    | Sla_ast.For_keys (n, recv, b) ->
        add n;
        walk_expr recv;
        walk_block b
    | Sla_ast.Select_stmt arms ->
        List.iter
          (fun (a : Sla_ast.select_arm) ->
             (match a.Sla_ast.skind with
              | Sla_ast.Sel_recv (ch, names) ->
                  walk_expr ch;
                  List.iter add names
              | Sla_ast.Sel_send (ch, v) ->
                  walk_expr ch;
                  walk_expr v
              | Sla_ast.Sel_default -> ()
              | Sla_ast.Sel_timeout e -> walk_expr e);
             walk_block a.Sla_ast.selbody)
          arms
  in
  (match changed_body with
   | Some body -> walk_block body
   | None -> ());
  List.iter walk_ty changed_sig_tys;
  List.iter
    (function
      | Sla_ast.Const c ->
          walk_ty c.Sla_ast.cty;
          walk_expr c.Sla_ast.cvalue
      | Sla_ast.Macro m ->
          (* Step 74: macro declarations stay verbatim in
             the skeleton, and an expansion of any of them
             inside the changed body can only name what
             its body names (plus generated externs /
             helpers, never sibling definitions), so every
             name in every macro body is a reference. *)
          walk_block m.Sla_ast.mbody
      | _ -> ())
    prog.Sla_ast.decls;
  refs

let rec ty_is_exotic = function
  | Sla_ast.Map_ty _ | Sla_ast.Set_ty _ | Sla_ast.Closure_ty _
  | Sla_ast.Iter_ty _ | Sla_ast.Ty_var _ | Sla_ast.Generic_ty _
  | Sla_ast.Ref_ty _ | Mut_ref_ty _ -> true
  | Sla_ast.Array_ty (t, _) | Sla_ast.Vec_ty t | Sla_ast.Slice_ty t
  | Sla_ast.Box_ty t | Sla_ast.Refcell_ty t
  | Sla_ast.Future_ty t | Sla_ast.Task_ty t -> ty_is_exotic t
  | Sla_ast.Rc_ty (_, t) -> ty_is_exotic t
  | Sla_ast.Prim _ | Sla_ast.Raw_ptr | Sla_ast.Struct_ty _
  | Sla_ast.Enum_ty _ -> false

let skeleton_program (prog : Sla_ast.program) ~name :
    Sla_ast.program option =
  let impl_ty = impl_target_of_name name in
  let changed =
    List.filter_map
      (function
        | Sla_ast.Func f when f.Sla_ast.fname = name -> Some f
        | _ -> None)
      prog.Sla_ast.decls
  in
  let changed_impls =
    match impl_ty with
    | None -> []
    | Some ty ->
        List.filter_map
          (function
            | Sla_ast.Impl im when im.Sla_ast.itype = ty -> Some im
            | _ -> None)
          prog.Sla_ast.decls
  in
  let target_ok, keep_method =
    match (impl_ty, changed_impls) with
    | None, _ -> (
        match changed with
        | [ f ]
          when (not f.Sla_ast.is_proto) && f.Sla_ast.ftparams = [] ->
            (true, None)
        | _ -> (false, None))
    | Some _, [ im ] -> (
        let named =
          match impl_method_of_name name with
          | Some meth ->
              List.filter
                (fun (m, _) -> m.Sla_ast.fname = meth)
                im.Sla_ast.imethods
          | None -> im.Sla_ast.imethods
        in
        match named with
        | [ (m, _) ]
          when (not m.Sla_ast.is_proto) && m.Sla_ast.ftparams = [] ->
            (true, Some m.Sla_ast.fname)
        | _ -> (false, None))
    | Some _, _ -> (false, None)
  in
  let generic_sibling =
    List.exists
      (function
        | Sla_ast.Func f -> f.Sla_ast.ftparams <> []
        | Sla_ast.Impl im ->
            List.exists
              (fun (m, _) ->
                 m.Sla_ast.ftparams <> []
                 && not
                      (impl_ty = Some im.Sla_ast.itype
                      && keep_method = Some m.Sla_ast.fname))
              im.Sla_ast.imethods
        | _ -> false)
      prog.Sla_ast.decls
  in
  if target_ok && not generic_sibling then
    let proto (g : Sla_ast.func_decl) : Sla_ast.func_decl =
      { g with
        Sla_ast.is_proto = true;
        Sla_ast.is_extern = false;
        Sla_ast.fno_mangle = false;
        Sla_ast.body = { Sla_ast.stmts = []; Sla_ast.tail = None } }
    in
    (* Step 49 referenced-only eligibility (see
       [collect_ref_names]): [Some refs] drops unreferenced
       top-level sibling protos, [None] keeps the full
       skeleton. *)
    let ref_only =
      let seen = Hashtbl.create 64 in
      let macro_names = ref [] in
      let dup = ref false in
      let exotic_sig (f : Sla_ast.func_decl) =
        ty_is_exotic f.Sla_ast.ret_ty
        || List.exists
             (fun (p : Sla_ast.param) -> ty_is_exotic p.Sla_ast.pty)
             f.Sla_ast.params
      in
      let blocked =
        List.exists
          (function
            | Sla_ast.Macro m ->
                macro_names := m.Sla_ast.mname :: !macro_names;
                false
            | Sla_ast.Func f ->
                if Hashtbl.mem seen f.Sla_ast.fname then dup := true;
                Hashtbl.replace seen f.Sla_ast.fname ();
                f.Sla_ast.fname = "sla_defcache_sentinel_macro"
                || exotic_sig f
            | Sla_ast.Impl im ->
                List.exists
                  (fun (m, _) ->
                     let mangled =
                       Printf.sprintf "__sla_m_%s_%s"
                         im.Sla_ast.itype m.Sla_ast.fname
                     in
                     if Hashtbl.mem seen mangled then dup := true;
                     Hashtbl.replace seen mangled ();
                     exotic_sig m)
                  im.Sla_ast.imethods
            | _ -> false)
          prog.Sla_ast.decls
      in
      (* A method mangling may collide with a function
         declared after the impl; recheck func names against
         the full seen set size. *)
      let func_count =
        List.fold_left
          (fun acc -> function Sla_ast.Func _ -> acc + 1 | _ -> acc)
          0 prog.Sla_ast.decls
      in
      let method_count =
        List.fold_left
          (fun acc -> function
            | Sla_ast.Impl im ->
                acc + List.length im.Sla_ast.imethods
            | _ -> acc)
          0 prog.Sla_ast.decls
      in
      if
        blocked || !dup
        || List.exists (fun n -> Hashtbl.mem seen n) !macro_names
        || Hashtbl.length seen <> func_count + method_count
      then None
      else
        let changed_decl =
          match (impl_ty, changed, changed_impls) with
          | None, [ f ], _ -> Some f
          | Some _, _, [ im ] -> (
              match
                List.filter
                  (fun (m, _) -> Some m.Sla_ast.fname = keep_method)
                  im.Sla_ast.imethods
              with
              | [ (m, _) ] -> Some m
              | _ -> None)
          | _ -> None
        in
        match changed_decl with
        | None -> None
        | Some f ->
            Some
              (collect_ref_names prog (Some f.Sla_ast.body)
                 (f.Sla_ast.ret_ty
                 :: List.map
                      (fun (p : Sla_ast.param) -> p.Sla_ast.pty)
                      f.Sla_ast.params))
    in
    let decls =
      List.filter_map
        (function
          | Sla_ast.Func g
            when impl_ty = None && g.Sla_ast.fname = name ->
              Some (Sla_ast.Func g)
          | Sla_ast.Func g -> (
              match ref_only with
              | Some refs
                when not (Hashtbl.mem refs g.Sla_ast.fname) ->
                  None
              | _ -> Some (Sla_ast.Func (proto g)))
          | Sla_ast.Impl im ->
              (* Step 50: referenced-only impl methods, same
                 eligibility as step 49.  Method/assoc calls
                 name the method in the changed body (walked
                 into [refs]); the only implicit dispatch is
                 the operator overloads [op_add]/[op_sub]/
                 [op_mul]/[op_div] on a binary operator
                 (sla_mono), so those four always keep a
                 proto.  An impl left with no methods drops
                 out entirely. *)
              let methods =
                List.filter_map
                  (fun (m, has_self) ->
                     if impl_ty = Some im.Sla_ast.itype
                        && keep_method = Some m.Sla_ast.fname
                     then Some (m, has_self)
                     else
                       match ref_only with
                       | Some refs
                         when (not
                                 (Hashtbl.mem refs
                                    m.Sla_ast.fname))
                              && not
                                   (List.mem m.Sla_ast.fname
                                      [ "op_add"; "op_sub";
                                        "op_mul"; "op_div" ]) ->
                           None
                       | _ -> Some (proto m, has_self))
                  im.Sla_ast.imethods
              in
              if methods = [] then None
              else
                Some
                  (Sla_ast.Impl
                     { im with Sla_ast.imethods = methods })
          | Sla_ast.Test _ -> None
          | d -> Some d)
        prog.Sla_ast.decls
    in
    Some { Sla_ast.decls }
  else None

let fresh_section_of_skeleton ~out ~name =
  match partition_sa_output out with
  | Some (body, _) ->
      let kinds =
        List.map
          (fun section ->
             match split_sa_output section with
             | [ it ] -> Some (it.sa_kind, section)
             | _ -> None)
          body
      in
      if List.exists (fun k -> k = None) kinds then None
      else
        let items = List.filter_map (fun k -> k) kinds in
        let funcs =
          List.filter_map
            (function
              | Sa_func n, section when n = name -> Some section
              | _ -> None)
            items
        in
        let others_ok =
          List.for_all
            (function
              | Sa_func n, _ -> n = name
              | Sa_extern _, _ -> true
              | _ -> false)
            items
        in
        (match funcs with
         | [ section ] when others_ok -> Some section
         | _ -> None)
  | None -> None

let splice_skeleton_changed ~prev_out ~name ~fresh_out =
  match
    ( partition_sa_output prev_out,
      fresh_section_of_skeleton ~out:fresh_out ~name )
  with
  | Some (body, tail), Some fresh -> (
      match body_index_of_func ~body ~name with
      | Some index -> splice_changed ~body ~index ~fresh ~tail
      | None -> None)
  | _ -> None

(* Layer 2b step 73: graph-shape splice.  A modelled
   import graph's whole SA does not pass the step-5/6
   audits: modelled [.sai] externs (including
   [sa_print_bytes]) are ordinary body-stream declarations
   emitted after the const table in declaration order, not
   generated head externs before it, so [partition_sa_output]
   refuses every real crate and the step-12 splice can
   never fire there.  This route replaces the changed
   section in place in the previous output -- head, consts,
   externs, helpers and every other section stay
   byte-identical, no canonical reassembly -- under audits
   adapted to that shape, every doubt [None]:
   - item order is preamble, consts, head helpers, body
     stream (externs/functions interleaved), body helpers,
     with no duplicate definition names and exactly one
     [Sa_func name];
   - the fresh section is the skeleton lowering's only
     function section (its externs/consts/helpers are
     discarded; the previous tail must already serve them);
   - counter alignment plus neighbour bounds: real
     function sections do not continue exactly (unemitted
     allocations leave register gaps between sections), so
     [audit_counter_order]'s exact continuation is false
     on this corpus and is not required here; instead the
     shifted section must sit strictly between its
     neighbours' counter bounds per family.  The caller
     must have run the strict allocation proof first
     (start-gap and per-family totals unchanged, const
     tables identical): that proof is what makes the
     minima-aligned shift equal the whole lowering's
     section, and the bounds audit is the local sanity
     check that it collides with no neighbour;
   - the tail delta audit below: the replacement
     section's tail requirements and generated-extern
     mentions are identical to the cached section's, so
     helper/const/extern registration replays exactly.
   The fresh section's trailing-whitespace separator is
   taken from the cached section it replaces. *)
let splice_graph_changed ~items ~name ~skeleton ~fresh_section =
  try
    let fresh =
      match fresh_section with
      | Some section -> (
          match body_item_of_section section with
          | Some { sa_kind = Sa_func n; _ } when n = name ->
              Some section
          | _ -> None)
      | None -> (
          match skeleton with
          | None -> None
          | Some skeleton ->
              let items =
                split_sa_output
                  (Sla_lower.lower_program skeleton)
              in
              let funcs =
                List.filter_map
                  (fun it ->
                     match it.sa_kind with
                     | Sa_func n -> Some (n, it.sa_text)
                     | _ -> None)
                  items
              in
              (match funcs with
               | [ (n, section) ] when n = name -> Some section
               | _ -> None))
    in
    match fresh with
    | None -> None
    | Some fresh ->
        (* Step 74: the caller splits the previous SA once
           (to decide the route) and hands the items in
           instead of paying a second whole-output split. *)
        let graph_rank = function
          | Sa_preamble -> 0
          | Sa_const _ -> 1
          | Sa_head_helper _ -> 2
          | Sa_extern _ | Sa_func _ -> 3
          | Sa_body_helper _ -> 4
        in
        let order_ok =
          let rec go prev = function
            | [] -> true
            | it :: rest ->
                let r = graph_rank it.sa_kind in
                r >= prev && go r rest
          in
          go 0 items
        in
        let seen = Hashtbl.create 64 in
        let dup =
          List.exists
            (fun it ->
               match it.sa_kind with
               | Sa_preamble | Sa_const _ -> false
               | Sa_extern n | Sa_func n | Sa_head_helper n
               | Sa_body_helper (_, n) ->
                   if Hashtbl.mem seen n then true
                   else begin
                     Hashtbl.add seen n ();
                     false
                   end)
            items
        in
        let func_items =
          List.filter_map
            (fun it ->
               match it.sa_kind with
               | Sa_func n -> Some (n, it.sa_text)
               | _ -> None)
            items
        in
        let cached =
          List.filter (fun (n, _) -> n = name) func_items
        in
        (match (order_ok, dup, cached) with
         | true, false, [ (_, cached_section) ] -> (
             match
               counter_align_delta ~cached:cached_section ~fresh
             with
             | None -> None
             | Some delta ->
                 let shifted =
                   shift_sa_section ~from:zero_counters
                     ~into:delta fresh
                 in
                 (* separator from the cached section *)
                 let rstrip s =
                   let i = ref (String.length s) in
                   while
                     !i > 0
                     && (match s.[!i - 1] with
                         | ' ' | '\t' | '\n' | '\r' -> true
                         | _ -> false)
                   do
                     decr i
                   done;
                   ( String.sub s 0 !i,
                     String.sub s !i (String.length s - !i) )
                 in
                 let shifted_core, _ = rstrip shifted in
                 let _, cached_sep = rstrip cached_section in
                 let replacement = shifted_core ^ cached_sep in
                 (* Neighbour bounds per counter family.
                    Step 74: only the target and its two
                    neighbours need counter spans; scanning
                    every function section of a whole SA to
                    find three spans was O(output) text work
                    for an O(section) audit. *)
                 let bounds_ok =
                   let rec find_neighbours prev_text = function
                     | [] -> None
                     | (n, _) :: rest when n = name ->
                         Some
                           ( Option.map section_counter_span
                               prev_text,
                             section_counter_span replacement,
                             match rest with
                             | (_, text) :: _ ->
                                 Some (section_counter_span text)
                             | [] -> None )
                     | (_, text) :: rest ->
                         find_neighbours (Some text) rest
                   in
                   match find_neighbours None func_items with
                   | None -> false
                   | Some (prev_span, span, next_span) ->
                       let fam get =
                         let cur = get span in
                         let prev_max =
                           match prev_span with
                           | Some s -> (
                               match get s with
                               | [] -> None
                               | vs ->
                                   Some (List.fold_left max 0 vs))
                           | None -> None
                         in
                         let next_min =
                           match next_span with
                           | Some s -> (
                               match get s with
                               | [] -> None
                               | v :: _ -> Some v)
                           | None -> None
                         in
                         (match (cur, prev_max) with
                          | v :: _, Some pm -> v > pm
                          | _ -> true)
                         &&
                         match (cur, next_min) with
                         | _ :: _, Some nm ->
                             List.fold_left max 0 cur < nm
                         | _ -> true
                       in
                       fam (fun s -> s.span_reg)
                       && fam (fun s -> s.span_label)
                       && fam (fun s -> s.span_macro)
                 in
                 if not bounds_ok then None
                 else
                   (* Tail delta audit: the replacement
                      section's tail requirements (helper /
                      string-const first references, in
                      order) and generated-extern mentions
                      are identical to the cached
                      section's.  Every other section is
                      byte-identical and the extern
                      declaration set is fixed by the
                      unchanged graph, so helper/const/
                      extern registration during a whole
                      lowering of the new graph replays the
                      previous sequence exactly and the
                      previous head/tail stays byte-exact.
                      Invisible registrations are covered
                      by the caller's const-table proof
                      (unused literals) and head-flag
                      identity (implied consts).  This is
                      stricter than the step-5 plan audit
                      (which compares helper sets, not
                      registration order) and needs no
                      scan of the other sections. *)
                   let tail_ok =
                     tail_requirements replacement
                     = tail_requirements cached_section
                     && section_mentions replacement
                          "sa_print_bytes"
                        = section_mentions cached_section
                            "sa_print_bytes"
                     && section_mentions replacement
                          "sa_fmt_f64_shortest_into"
                        = section_mentions cached_section
                            "sa_fmt_f64_shortest_into"
                   in
                   if not tail_ok then None
                   else
                     Some
                       (String.concat ""
                          (List.map
                             (fun it ->
                                match it.sa_kind with
                                | Sa_func n when n = name ->
                                    replacement
                                | _ -> it.sa_text)
                             items)))
         | _ -> None)
  with _ -> None

(* Layer 2b step 13: source-level end-to-end entry.  Given
   the previous whole lowering [prev_out], the new [source]
   and the one changed definition [name], parse the source,
   skeleton-lower it (step 12) and splice the fresh section
   into [prev_out] through the step-10 audits.  Unlike the
   [option] entries above, every refusal carries its
   [fallback_reason] so the caller can log why it fell back
   to a whole lowering instead of guessing: parse failure,
   unknown / duplicated / prototype / generic changed
   definition, a generic sibling (monomorphization could
   instantiate a body the skeleton no longer has), a
   skeleton lowering failure, or [Splice_rejected] when the
   fresh section shape, the previous partition, the counter
   audits or the previous tail do not accept the splice.
   The source is parsed as-is, without import expansion:
   callers with imports must hand in the expanded source
   (the same text [prev_out] was lowered from).  This entry
   never touches the default dump-sa path; [Ok out] is
   byte-identical to the new whole lowering on the probe
   differentials, and any doubt is [Error _], never a guess. *)
type fallback_reason =
  | Parse_failed of string
  | Unknown_changed of string
  | Duplicate_changed of string
  | Proto_changed of string
  | Generic_changed of string
  | Generic_sibling of string
  | Lower_failed of string
  | Splice_rejected
  | No_change
  | Multiple_changed of string list
  | Non_func_changed of string
  | Structure_changed
  | Prev_missing
  | Prev_corrupt of string
  | Prev_version of string
  | Prev_envtag of string
  | Lock_timeout
  | Lock_unavailable of string

let fallback_reason_name = function
  | Parse_failed msg -> "parse_failed: " ^ msg
  | Unknown_changed name -> "unknown_changed: " ^ name
  | Duplicate_changed name -> "duplicate_changed: " ^ name
  | Proto_changed name -> "proto_changed: " ^ name
  | Generic_changed name -> "generic_changed: " ^ name
  | Generic_sibling name -> "generic_sibling: " ^ name
  | Lower_failed msg -> "lower_failed: " ^ msg
  | Splice_rejected -> "splice_rejected"
  | No_change -> "no_change"
  | Multiple_changed names ->
      "multiple_changed: " ^ String.concat "," names
  | Non_func_changed name -> "non_func_changed: " ^ name
  | Structure_changed -> "structure_changed"
  | Prev_missing -> "prev_missing"
  | Prev_corrupt msg -> "prev_corrupt: " ^ msg
  | Prev_version v -> "prev_version: " ^ v
  | Prev_envtag v -> "prev_envtag: " ^ v
  | Lock_timeout -> "lock_timeout"
  | Lock_unavailable msg -> "lock_unavailable: " ^ msg

(* Layer 2b step 51: a caller that already parsed [source]
   for the start-gap proof (compile_prev_or_whole) threads
   the program -- and the skeleton when it computed one --
   into the splice instead of parsing the current source a
   second time.  [pp_skeleton = None] means not computed
   yet; [Some s] is exactly [skeleton_program pp_prog ~name]
   for the same [name].  The AST has no mutable fields and
   lowering never mutates its input decls, so reuse is
   byte-identical to a fresh parse.

   Layer 2b step 56: [pp_fresh_section] carries the changed
   section the allocation proof already lowered (skeleton +
   sentinel, step 26) so the splice need not lower the
   skeleton a second time.  The sentinel decls sit after
   every skeleton decl and lowering emits in decl order, so
   the changed section -- emitted before the sentinel
   function lowers, its counters allocated before any
   sentinel allocation -- is the section a skeleton-only
   lowering produces; the probe differentials that claim
   across string/macro/closure/helper/extern/impl shapes
   and the successive chain.  [Some] only when the proof
   shape was exactly [changed; sentinel]; the splice still
   verifies the section is the named user function and
   [splice_changed]/[splice_cached] audit the result, and
   any other shape takes the step-51 lowering path. *)
type preparsed = {
  pp_prog : Sla_ast.program;
  pp_skeleton : Sla_ast.program option option;
  pp_fresh_section : string option;
  (* step 73: the proof-lowered changed section without
     the step-56 audit gate, for the graph splice whose
     own tail/const audits discharge what the gate
     protected on the [splice_cached] route *)
  pp_changed_section : string option;
}

let splice_source_changed_pp ~preparsed ~prev_out ~name ~source :
    (string, fallback_reason) result =
  let frontend_error span msg =
    Printf.sprintf "%d:%d: %s" span.Sla_error.line
      span.Sla_error.col msg
  in
  match
    (match preparsed with
     | Some pp -> Ok pp.pp_prog
     | None ->
         (try Ok (Sla_parser.parse_source source)
          with
          | Sla_error.Error (span, msg) ->
              Error (Parse_failed (frontend_error span msg))
          | Failure msg -> Error (Parse_failed msg)))
  with
  | Error _ as err -> err
  | Ok prog -> (
      let impl_ty = impl_target_of_name name in
      let target_impls =
        match impl_ty with
        | None -> []
        | Some ty ->
            List.filter_map
              (function
                | Sla_ast.Impl im when im.Sla_ast.itype = ty ->
                    Some im
                | _ -> None)
              prog.Sla_ast.decls
      in
      let keep_method =
        match (impl_method_of_name name, target_impls) with
        | Some meth, [ _ ] -> Some meth
        | None, [ im ] -> (
            match im.Sla_ast.imethods with
            | [ (m, _) ] -> Some m.Sla_ast.fname
            | _ -> None)
        | _ -> None
      in
      let generic_sibling =
        (* AX verify skip: a threaded skeleton proves
           [skeleton_program] already scanned this exact
           program and found no generic function/method
           (its scan is the stricter one: it does not
           exempt the changed name), so this scan's
           verdict is [None] without re-walking the
           decls.  No skeleton, the scan runs as before
           and the fallback reason is unchanged. *)
        match preparsed with
        | Some { pp_skeleton = Some (Some _); _ } -> None
        | _ ->
            List.find_map
              (function
                | Sla_ast.Func f
                  when f.Sla_ast.fname <> name
                       && f.Sla_ast.ftparams <> [] ->
                    Some f.Sla_ast.fname
                | Sla_ast.Impl im ->
                    List.find_map
                      (fun (m, _) ->
                         if m.Sla_ast.ftparams <> []
                            && not
                                 (impl_ty
                                  = Some im.Sla_ast.itype
                                  && keep_method
                                     = Some m.Sla_ast.fname)
                         then Some m.Sla_ast.fname
                         else None)
                      im.Sla_ast.imethods
                | _ -> None)
              prog.Sla_ast.decls
      in
      (* Resolve the changed definition to its SA section
         name, or the exact fallback reason (step 21: an
         [impl:T] name resolves to the mangled method). *)
      let resolved : (string, fallback_reason) result =
        match impl_ty with
        | Some ty -> (
            match target_impls with
            | [] -> Error (Unknown_changed name)
            | _ :: _ :: _ -> Error (Duplicate_changed name)
            | [ im ] -> (
                let named =
                  match impl_method_of_name name with
                  | Some meth ->
                      List.filter
                        (fun (m, _) -> m.Sla_ast.fname = meth)
                        im.Sla_ast.imethods
                  | None -> im.Sla_ast.imethods
                in
                match named with
                | [] -> Error (Unknown_changed name)
                | _ :: _ :: _
                  when impl_method_of_name name = None ->
                    Error Splice_rejected
                | _ :: _ :: _ -> Error (Duplicate_changed name)
                | [ (m, _) ] when m.Sla_ast.is_proto ->
                    Error (Proto_changed name)
                | [ (m, _) ] when m.Sla_ast.ftparams <> [] ->
                    Error (Generic_changed name)
                | [ (m, _) ] ->
                    Ok
                      (Printf.sprintf "__sla_m_%s_%s" ty
                         m.Sla_ast.fname)))
        | None -> (
            let changed =
              List.filter_map
                (function
                  | Sla_ast.Func f when f.Sla_ast.fname = name ->
                      Some f
                  | _ -> None)
                prog.Sla_ast.decls
            in
            match changed with
            | [] -> Error (Unknown_changed name)
            | _ :: _ :: _ -> Error (Duplicate_changed name)
            | [ f ] when f.Sla_ast.is_proto ->
                Error (Proto_changed name)
            | [ f ] when f.Sla_ast.ftparams <> [] ->
                Error (Generic_changed name)
            | [ _ ] -> Ok name)
      in
      match resolved with
      | Error _ as err -> err
      | Ok sa_name -> (
          match generic_sibling with
          | Some sibling -> Error (Generic_sibling sibling)
          | None -> (
              match
                (match preparsed with
                 | Some { pp_skeleton = Some skeleton; _ } ->
                     skeleton
                 | _ -> skeleton_program prog ~name)
              with
              | None -> Error Splice_rejected
              | Some skeleton -> (
                  (* step 56: proof-lowered fresh section, when
                     threaded and naming this definition,
                     splices directly; anything else lowers
                     the skeleton as step 51 did *)
                  match
                    (match preparsed with
                     | Some { pp_fresh_section = Some fresh; _ } -> (
                         match body_item_of_section fresh with
                         | Some { sa_kind = Sa_func n; _ }
                           when n = sa_name ->
                             Some fresh
                         | _ -> None)
                     | _ -> None)
                  with
                  | Some fresh -> (
                      match partition_sa_output prev_out with
                      | Some (body, tail) -> (
                          match
                            body_index_of_func ~body ~name:sa_name
                          with
                          | Some index -> (
                              match
                                splice_changed_gen
                                  ~counter_preverified:
                                    (counter_clean_primed
                                       prev_out)
                                  ~body ~index ~fresh ~tail
                              with
                              | Some out -> Ok out
                              | None -> Error Splice_rejected)
                          | None -> Error Splice_rejected)
                      | None -> Error Splice_rejected)
                  | None -> (
                  match
                    (try Ok (Sla_lower.lower_program skeleton)
                     with
                     | Sla_error.Error (span, msg) ->
                         Error
                           (Lower_failed
                              (frontend_error span msg))
                     | Failure msg -> Error (Lower_failed msg))
                  with
                  | Error _ as err -> err
                  | Ok fresh_out -> (
                      match
                        splice_skeleton_changed ~prev_out
                          ~name:sa_name ~fresh_out
                      with
                      | Some out -> Ok out
                      | None -> Error Splice_rejected))))))

(* Layer 2b step 14: caller entry behind a flag.  A caller
   that already holds [prev_out] for the previous source and
   knows the one changed definition [name] calls this
   instead of lowering whole: with [enabled] false it always
   runs [whole] (the default path is byte-for-byte the old
   one); with [enabled] true it splices when step 13 accepts
   and runs [whole] exactly once on any [fallback_reason],
   reporting which route produced the output so the caller
   can log splices and fallbacks.  [whole] is a thunk owned
   by the caller, so filename / import-expansion semantics
   stay with the caller's whole lowering and this module
   gains no frontend dependency; [source] must be the same
   expanded text [whole] would lower.  The flag value parser
   defaults on (unset enables), an explicit 0/false/off
   disables, and a mistyped value disables conservatively. *)
type compile_outcome =
  | Spliced
  | Cached_no_change
  | Whole_disabled
  | Whole_fallback of fallback_reason

let compile_outcome_name = function
  | Spliced -> "spliced"
  | Cached_no_change -> "cached_no_change"
  | Whole_disabled -> "whole_disabled"
  | Whole_fallback reason ->
      "whole_fallback: " ^ fallback_reason_name reason

let splice_source_changed ~prev_out ~name ~source =
  splice_source_changed_pp ~preparsed:None ~prev_out ~name ~source

let compile_changed_or_whole_pp ~preparsed ~enabled ~prev_out ~name
    ~source ~whole : string * compile_outcome =
  if not enabled then (whole (), Whole_disabled)
  else
    match
      splice_source_changed_pp ~preparsed ~prev_out ~name ~source
    with
    | Ok out -> (out, Spliced)
    | Error reason -> (whole (), Whole_fallback reason)

let compile_changed_or_whole ~enabled ~prev_out ~name ~source
    ~whole =
  compile_changed_or_whole_pp ~preparsed:None ~enabled ~prev_out
    ~name ~source ~whole

(* Default on: unset means enabled; only an explicit
   "0"/"false"/"off" disables.  Any other value is treated
   as a typo and disables (conservative: never splice on a
   flag we do not understand).  Every cache doubt still
   falls back to the whole compile inside the entries. *)
let enabled_of_flag_value = function
  | None -> true
  | Some ("1" | "true" | "on") -> true
  | Some ("0" | "false" | "off") -> false
  | Some _ -> false

let enabled_of_env () =
  enabled_of_flag_value (Sys.getenv_opt "SLA_DEFCACHE")

(* Layer 2b step 15: detect the one changed definition from
   [prev_source] vs [source] so a real caller holding only the
   previous source/output pair need not know [name] itself.
   Conservative, [Error _] (whole fallback) unless the two
   splits have identical (name, kind) sequences and exactly
   one section hash differs, and that section is a [Func]:
   added / removed / renamed / reordered definitions are
   [Structure_changed], zero diffs [No_change], several diffs
   [Multiple_changed], and a lone const/struct/preamble
   diff [Non_func_changed] (its dependents may all shift).
   Step 21: a lone [impl] diff is accepted by name here;
   [splice_source_changed] still refuses multi-method or
   duplicate impls, so detection widening alone never
   splices an unproven shape.
   A comment-only edit inside the one function still counts
   as changed; splicing its identical lowering is harmless.
   Step 23 audit: a lone [macro]/[trait] section diff is
   [Non_func_changed] like const/struct (every expansion /
   dependent may shift), and naming a macro directly at
   [splice_source_changed] is [Unknown_changed] -- macros
   never splice.  A changed function that calls a macro
   does splice: the skeleton keeps the macro declaration
   verbatim and the macro counter audit aligns the fresh
   [__sla_macro<N>_] span onto its cached slot; growing
   the expansion count before a later macro user breaks
   far-side exact continuation and refuses.  [trait]
   declarations are textual only in the current parser
   subset (whole lowering rejects them, so no persisted
   prev pair can exist for such a source): detection may
   name the one changed function, but the splice entry
   then refuses [Parse_failed] and whole runs, preserving
   whole behaviour exactly.  When the parser grows trait
   declarations, that probe must flip to a splice
   differential. *)
(* Step 22 detection: a lone changed impl section is
   pinpointed to its one changed method by comparing each
   method's source slice (fspan) between the two parses.
   Exactly one differing method -> [impl:T.method]; several
   -> [Multiple_changed]; none (header/comment outside the
   methods) -> [Non_func_changed], whole fallback.  Any
   doubt (parse failure, duplicate impls, method shape
   shift) keeps the bare section name, whose splice then
   refuses exactly as step 21 did. *)
let pinpoint_impl_method ~prev_source ~source ~prev_def ~cur_def :
    (string, fallback_reason) result =
  let name = cur_def.name in
  match impl_target_of_name name with
  | None -> Ok name
  | Some ty -> (
      let impls_of src =
        try
          let prog = Sla_parser.parse_source src in
          Some
            (List.filter_map
               (function
                 | Sla_ast.Impl im when im.Sla_ast.itype = ty ->
                     Some im
                 | _ -> None)
               prog.Sla_ast.decls)
        with _ -> None
      in
      (* [fspan] is the [fn] token only, so a method slice
         runs from its start to the next method start (the
         last to the section end); the header slice before
         the first method must match exactly. *)
      let slices src (d : def) (im : Sla_ast.impl_decl) =
        let starts =
          List.map
            (fun (m, _) -> m.Sla_ast.fspan.Sla_error.start)
            im.Sla_ast.imethods
        in
        let sec_end = d.offset + String.length d.section in
        let bounds = starts @ [ sec_end ] in
        let ok =
          List.for_all
            (fun a -> d.offset <= a && a <= sec_end)
            starts
        in
        if not ok then None
        else
          let rec go = function
            | a :: (b :: _ as rest) ->
                if a > b then None
                else
                  Option.map
                    (fun tl -> String.sub src a (b - a) :: tl)
                    (go rest)
            | [ _ ] -> Some []
            | [] -> Some []
          in
          match (starts, go bounds) with
          | first :: _, Some ms ->
              Some
                ( String.sub src d.offset (first - d.offset),
                  ms )
          | _ -> None
      in
      match (impls_of prev_source, impls_of source) with
      | Some [ pim ], Some [ cim ] -> (
          let pnames =
            List.map (fun (m, _) -> m.Sla_ast.fname) pim.Sla_ast.imethods
          in
          let cnames =
            List.map (fun (m, _) -> m.Sla_ast.fname) cim.Sla_ast.imethods
          in
          if pnames <> cnames then Ok name
          else
            match
              ( slices prev_source prev_def pim,
                slices source cur_def cim )
            with
            | Some (ph, pms), Some (ch, cms) ->
                if ph <> ch then Error (Non_func_changed name)
                else
                  let diffs =
                    List.filter_map
                      (fun (meth, (a, b)) ->
                         if a <> b then Some meth else None)
                      (List.combine cnames (List.combine pms cms))
                  in
                  (match diffs with
                   | [ meth ] ->
                       Ok (Printf.sprintf "impl:%s.%s" ty meth)
                   | [] -> Error (Non_func_changed name)
                   | ms ->
                       Error
                         (Multiple_changed
                            (List.map
                               (Printf.sprintf "impl:%s.%s" ty)
                               ms)))
            | _ -> Ok name)
      | _ -> Ok name)

let single_changed_def ~prev_source ~source :
    (string, fallback_reason) result =
  (* AX: diff-localized seed split first; [None] is every
     shape the construction cannot prove, and the full
     detection below decides those exactly as before. *)
  match split_definitions_of_edit ~prev_source ~source with
  | Some name -> Ok name
  | None ->
  let prev = split_definitions prev_source in
  let cur = split_definitions source in
  let shape defs = List.map (fun d -> (d.name, d.kind)) defs in
  if shape prev <> shape cur then Error Structure_changed
  else
    let changed =
      List.filter_map
        (fun (a, b) ->
           if a.hash = b.hash then None else Some (a, b))
        (List.combine prev cur)
    in
    match changed with
    | [] -> Error No_change
    | [ (_, d) ] when d.kind = Func -> Ok d.name
    | [ (pd, d) ] when d.kind = Impl ->
        pinpoint_impl_method ~prev_source ~source ~prev_def:pd
          ~cur_def:d
    | [ (_, d) ] -> Error (Non_func_changed d.name)
    | ds ->
        Error
          (Multiple_changed (List.map (fun (_, d) -> d.name) ds))

(* Caller entry holding the previous source/output pair:
   disabled runs [whole] untouched; enabled detects the one
   changed function and splices, else runs [whole] once with
   the detection/splice reason.  Persistence of the pair is
   step 16 below.

   Layer 2b step 17: exact no-change shortcut.  Enabled and
   [source] byte-identical to [prev_source] returns [prev_out]
   without running [whole]: lowering is deterministic on the
   expanded text (the wired caller excludes [@import], so no
   external file can have shifted under an identical source),
   and the persisted pair is version-pinned at load.  Only
   exact equality shortcuts; a hash-equal but textually
   different source still goes through detection below, so
   every other route and fallback reason is unchanged. *)
(* Layer 2b step 25: start-gap proof.  [counter_align_delta]
   aligns section minima, which silently absorbs a change in
   allocations before the first emitted name: adding an
   unused closure binding at the changed section start
   (allocated [closure_<name>_<reg>], never emitted) left
   the emitted span width unchanged, passed both neighbour
   audits, and spliced byte-different from whole (later
   sections off by one) -- a silent mis-splice found by
   audit.  The prev pair holds both sources, and both
   skeletons share the same preamble (only the changed
   definition differs), so each counter family's fresh
   minimum encodes preamble allocations plus that version's
   start gap: minima must match exactly, else the gap
   changed and the splice refuses.  This also catches
   parameter-count changes shifting the first emitted reg.
   If either skeleton cannot be lowered here, defer to the
   downstream splice audits (which refuse on their own
   doubts) rather than inventing a verdict.

   Layer 2b step 26: allocation-total proof.  Auditing the
   step-25 minima proof against label/macro start-gap
   shapes found the same hole at every other position: an
   unused closure at the END of a void changed definition
   allocates its reg after the last emitted name, so
   minima and emitted width are unchanged, both neighbour
   audits pass, and later sections splice off by one
   (byte-different from whole); likewise a changed
   definition emitting no reg at all (empty span, [None =
   None] minima) gaining an unused closure, and macro /
   label constructs inside such a closure riding the same
   reg shift.  Minima alone cannot see unemitted
   allocations after the first emitted name, and the label
   audit (strictly increasing, gaps allowed) cannot see
   label-total growth absorbed by a gap.  The proof now
   appends a sentinel macro + function after the skeleton:
   the sentinel emits a reg, a label and a macro name as
   its first allocations of each family, so its section
   minima encode preamble + changed-definition allocation
   TOTALS per family.  Changed-section minima (start gap)
   and sentinel minima (totals) must both match exactly
   between prev and new, else [Whole_fallback
   Splice_rejected] and whole stays byte-exact.  String
   consts keep their existing guard ([counter_align_delta]
   requires identical [span_str] sets, tail audit predicts
   the const table).  A source already defining the
   sentinel names, or a sentinel lowering/partition shape
   failure while the plain skeleton lowers cleanly,
   refuses; a skeleton that cannot be built or lowered at
   all defers to the downstream splice, which refuses on
   its own with its own reason. *)
(* No [__sla_] prefix: that namespace is helper territory
   for [classify_helper]/[skeleton_plan]. *)
let sentinel_fn_name = "sla_defcache_sentinel_fn"
let sentinel_macro_name = "sla_defcache_sentinel_macro"

let sentinel_source =
  "macro sla_defcache_sentinel_macro(out: i32, v) \
   { out = v + v; } \
   fn sla_defcache_sentinel_fn() -> i32 { \
   let s = sla_defcache_sentinel_macro(1); \
   if s > 0 { return s; } return 0; }"

(* Parsed once: the AST is immutable and lowering does not
   mutate input decls (step 51), so every proof may share
   these decls. *)
let sentinel_prog = lazy (Sla_parser.parse_source sentinel_source)

(* Step 73: [Proof_spans] also carries the skeleton const
   table [(number, content)].  Counter alignment only
   proves the changed section references the same
   [SLA_STR_<k>] set; a string-literal content edit
   (["aaa"] -> ["bbb"]) keeps that set and every counter
   total, yet the spliced output would reuse the previous
   tail's stale const content -- a silent mis-splice the
   step-73 real-corpus audit reproduced on the
   single-file path.  Prev/cur skeleton const tables must
   be identical for the splice to proceed. *)
type allocation_proof =
  | Proof_defer
  | Proof_refuse
  | Proof_spans of
      counter_span * counter_span * (int * string) list

let body_func_sections body =
  List.filter_map
    (fun section ->
       match split_sa_output section with
       | [ it ] -> (
           match it.sa_kind with
           | Sa_func n -> Some (n, section)
           | _ -> None)
       | _ -> None)
    body

let plain_skeleton_ok skeleton =
  try
    match
      partition_sa_output (Sla_lower.lower_program skeleton)
    with
    | Some (body, _) ->
        (match body_func_sections body with
         | [ _ ] -> true
         | _ -> false)
    | None -> false
  with _ -> false

(* Layer 2b step 61: reuse the previous program's decls
   for the current source, re-parsing only the one changed
   [fn] section.  Profiling (step 60) put the cur-source
   full parse at ~61% of a successive-compile rep; the prev
   parse already sits in the step-52 memo.  Reuse is
   attempted only under strict correspondence, any doubt
   returning [None] for the old full parse:
   - split shape identical, exactly one changed definition,
     a plain [Func] carrying [name] (impl-method changes
     keep the full parse for now);
   - every split definition maps to exactly one AST decl
     (preamble maps to none; [type]/[trait]/[other] bail)
     and the (kind, name) signature sequence equals the
     prev program's decl sequence, so the changed decl's
     index is known, not guessed (duplicate [#n] names
     mismatch and bail);
   - no generic function/method anywhere in prev, and the
     re-parsed changed fn is not generic/proto/extern: the
     parser's textual type-surface pre-scan seeds generic
     names, which a decl-derived seed cannot reproduce
     exactly once generics exist;
   - raw keyword counts in prev source ([struct]/[enum]/
     [fn] as whole words, strings/comments included, so
     overcounting only bails) equal the decl counts, and
     the changed section holds no [struct]/[enum] and
     exactly its own [fn]: the pre-scan is textual, so a
     keyword in a non-decl position would seed a name the
     decl-derived seed lacks.
   The seed handed to the section parse is then exactly
   the cur full parse's type surface (struct/enum names
   and variant payload kinds from the unchanged decls,
   no generic names), the only cross-decl parser state
   besides macro redeclaration, which a changed [fn]
   cannot trigger.  Changed-decl spans are section-local;
   lowering output does not embed spans, and a lowering
   failure still falls back to [whole], which re-parses
   the real source for its diagnostics. *)
let decl_signature = function
  | Sla_ast.Func f -> ("func", f.Sla_ast.fname)
  | Sla_ast.Test t -> ("test", t.Sla_ast.tname)
  | Sla_ast.Import (path, _) -> ("import", path)
  | Sla_ast.Struct s -> ("struct", s.Sla_ast.sname)
  | Sla_ast.Enum e -> ("enum", e.Sla_ast.ename)
  | Sla_ast.Impl im -> ("impl", im.Sla_ast.itype)
  | Sla_ast.Const c -> ("const", c.Sla_ast.cname)
  | Sla_ast.Macro m -> ("macro", m.Sla_ast.mname)
  | Sla_ast.Using (prefix, _) -> ("using", prefix)
  | Sla_ast.Sublanguage_reg (kind, _) -> ("sublanguage", kind)
  | Sla_ast.Shader sh -> ("shader", sh.Sla_ast.shname)
  | Sla_ast.Check_hook (name, _) -> ("check_hook", name)
  | Sla_ast.Type_alias ad -> ("type_alias", ad.Sla_ast.aname)

let split_signature d =
  let strip prefix =
    let m = String.length prefix in
    if
      String.length d.name > m
      && String.sub d.name 0 m = prefix
    then Some (String.sub d.name m (String.length d.name - m))
    else None
  in
  match d.kind with
  | Preamble -> Some None
  | Import -> (
      match strip "@import:" with
      | Some path -> Some (Some ("import", path))
      | None -> None)
  | Test -> (
      match strip "@test:" with
      | Some tname -> Some (Some ("test", tname))
      | None -> None)
  | Impl -> (
      match strip "impl:" with
      | Some ty -> Some (Some ("impl", ty))
      | None -> None)
  | Func | Extern -> Some (Some ("func", d.name))
  | Struct -> Some (Some ("struct", d.name))
  | Enum -> Some (Some ("enum", d.name))
  | Const -> Some (Some ("const", d.name))
  | Macro -> Some (Some ("macro", d.name))
  | Type_alias | Trait | Other -> None

(* Layer 2b step 64: one pass counting the bounded words
   [struct]/[enum]/[fn] together, replacing three separate
   [count_word] scans of [prev_source] and three of the
   changed section in [reuse_prev_prog].  Equivalence with
   the three scans: each old scan counts a bounded match
   and jumps past it, otherwise advances one char.  The
   three words start with distinct letters (s/e/f) and no
   word contains another word's first letter in its
   interior ("struct": t,r,u,c,t; "enum": n,u,m; "fn": n),
   so a jump over a matched word in one scan can never
   skip the start of a match for another word, and the
   single pass below makes exactly the same jumps. *)
let count_struct_enum_fn s =
  let n = String.length s in
  let bounded i m =
    (i = 0 || not (is_ident_char s.[i - 1]))
    && (i + m = n || not (is_ident_char s.[i + m]))
  in
  let rec go i ns ne nf =
    if i >= n then (ns, ne, nf)
    else
      match s.[i] with
      | 's'
        when i + 6 <= n && bounded i 6 && s.[i + 1] = 't'
             && s.[i + 2] = 'r' && s.[i + 3] = 'u'
             && s.[i + 4] = 'c' && s.[i + 5] = 't' ->
          go (i + 6) (ns + 1) ne nf
      | 'e'
        when i + 4 <= n && bounded i 4 && s.[i + 1] = 'n'
             && s.[i + 2] = 'u' && s.[i + 3] = 'm' ->
          go (i + 4) ns (ne + 1) nf
      | 'f'
        when i + 2 <= n && bounded i 2 && s.[i + 1] = 'n' ->
          go (i + 2) ns ne (nf + 1)
      | _ -> go (i + 1) ns ne nf
  in
  go 0 0 0 0

(* Layer 2b step 65: one walk for the shape check and the
   changed list in [reuse_prev_prog], replacing two
   [(name, kind)] shape lists (800 pairs on the 400-def
   chain), a [List.combine] and a [mapi]/[filter_map] pass.
   [None] exactly when the old shape lists differed (length,
   name or kind at any index); otherwise [Some] of the
   hash-differing [(index, prev, cur)] triples in index
   order, exactly the old [changed]. *)
let shape_changed prev cur =
  let rec go i acc = function
    | [], [] -> Some (List.rev acc)
    | a :: pa, b :: cb ->
        if a.name <> b.name || a.kind <> b.kind then None
        else
          go (i + 1)
            (if a.hash = b.hash then acc else (i, a, b) :: acc)
            (pa, cb)
    | _ -> None
  in
  go 0 [] (prev, cur)

(* Layer 2b step 66: one walk matching split signatures
   against decl signatures in [reuse_prev_prog], replacing
   a [split_signature] list, an [exists] scan, a
   [filter_map] expected list and a [decl_signature] list
   (three 400-cell lists on the chain).  [false] exactly
   when the old code bailed: any [split_signature] is
   [None], or the decl signatures differ from the expected
   list (preamble entries, [Some None], contribute nothing
   to expected and consume no decl). *)
let signatures_match prev decls =
  let rec go prev decls =
    match prev with
    | [] -> decls = []
    | d :: rest -> (
        match split_signature d with
        | None -> false
        | Some None -> go rest decls
        | Some (Some sig_) -> (
            match decls with
            | [] -> false
            | decl :: decls' ->
                decl_signature decl = sig_ && go rest decls'))
  in
  go prev decls

(* Decl index of split entry [def_idx]: entries before it
   that consume a decl.  Only called after
   [signatures_match] passed, so every [split_signature]
   is [Some _] and [<> Some None] is exactly
   [kind <> Preamble]; replaces the mapi/filter/length
   over the old signatures list. *)
let decl_index_before prev def_idx =
  let rec go i acc = function
    | [] -> acc
    | d :: rest ->
        if i >= def_idx then acc
        else go (i + 1) (if d.kind = Preamble then acc else acc + 1) rest
  in
  go 0 0 prev

(* Layer 2b step 67: one fold over prev decls computing
   everything [reuse_prev_prog] used to scan for separately:
   generic existence (was [List.exists]), struct/enum/func
   counts (was three [count_decl] folds plus an impl-method
   fold) and the parser seed (was two [filter_map]s and a
   [concat_map]) -- seven walks over the decl list become
   one.  Seed lists keep decl order (reversed accumulation,
   one [List.rev] each; variants fold in order then rev).
   Tradeoff: seed name lists are built even when the
   generic/count checks then bail, where the old code built
   them only after passing; they are proportional to
   struct/enum count, empty on a func-only chain. *)
let decl_stats_seed decls =
  let generic, nstruct, nenum, nfn, structs_rev, enums_rev,
      variants_rev =
    List.fold_left
      (fun (generic, ns, ne, nfn, structs, enums, variants) decl ->
         match decl with
         | Sla_ast.Func f ->
             ( generic || f.Sla_ast.ftparams <> [],
               ns, ne, nfn + 1, structs, enums, variants )
         | Sla_ast.Impl im ->
             ( generic
               || List.exists
                    (fun (m, _) -> m.Sla_ast.ftparams <> [])
                    im.Sla_ast.imethods,
               ns, ne,
               nfn + List.length im.Sla_ast.imethods,
               structs, enums, variants )
         | Sla_ast.Struct s ->
             ( generic, ns + 1, ne, nfn,
               s.Sla_ast.sname :: structs, enums, variants )
         | Sla_ast.Enum e ->
             ( generic, ns, ne + 1, nfn, structs,
               e.Sla_ast.ename :: enums,
               List.fold_left
                 (fun acc v ->
                    ( e.Sla_ast.ename,
                      v.Sla_ast.vname,
                      if v.Sla_ast.vtuple then `Tuple
                      else if v.Sla_ast.vfields <> [] then `Struct
                      else `Unit )
                    :: acc)
                 variants e.Sla_ast.evariants )
         | _ -> (generic, ns, ne, nfn, structs, enums, variants))
      (false, 0, 0, 0, [], [], [])
      decls
  in
  ( generic, nstruct, nenum, nfn,
    ( List.rev structs_rev, List.rev enums_rev, [],
      List.rev variants_rev ) )

let reuse_prev_prog ~prev_source ~prev_prog ~source ~name :
    Sla_ast.program option =
  try
    let prev = split_definitions prev_source in
    let cur = split_definitions source in
    match shape_changed prev cur with
    | None -> None
    | Some changed -> (
        match changed with
      | [ (def_idx, _pd, cd) ]
        when cd.kind = Func && cd.name = name -> (
            let decls = prev_prog.Sla_ast.decls in
            if not (signatures_match prev decls) then None
            else
              let generic, nstruct, nenum, fn_expected, seed =
                decl_stats_seed decls
              in
              let prev_struct, prev_enum, prev_fn =
                count_struct_enum_fn prev_source
              in
              let cd_struct, cd_enum, cd_fn =
                count_struct_enum_fn cd.section
              in
              if
                generic
                || prev_struct <> nstruct
                || prev_enum <> nenum
                || prev_fn <> fn_expected
                || cd_struct <> 0 || cd_enum <> 0 || cd_fn <> 1
              then None
              else
                (* AX seed-complete: the guards above prove
                   the section's own type surface empty --
                   no bounded [struct]/[enum] word anywhere
                   in it (strings/comments counted), and its
                   one [fn] word seeds a generic name only
                   for a generic header, whose parse then
                   bails on [ftparams] or raises into the
                   [None] below either way -- so the parser
                   skips its own-surface pre-scan. *)
                match
                  (Sla_parser.parse_source ~seed
                     ~seed_complete:true cd.section)
                    .Sla_ast.decls
                with
                | [ Sla_ast.Func f ]
                  when f.Sla_ast.fname = name
                       && f.Sla_ast.ftparams = []
                       && (not f.Sla_ast.is_proto)
                       && not f.Sla_ast.is_extern ->
                    let decl_idx = decl_index_before prev def_idx in
                    Some
                      { Sla_ast.decls =
                          List.mapi
                            (fun i d ->
                               if i = decl_idx then Sla_ast.Func f
                               else d)
                            decls }
                | _ -> None)
        | _ -> None)
  with _ -> None

(* Returns the proof plus, when [source] parsed, the
   preparsed program/skeleton for the splice to reuse
   (step 51); a parse failure yields [None] and the splice
   re-parses to report its own [Parse_failed].  Step 61:
   [prog_override] is a step-61 reused-decl program for
   exactly this [source], standing in for its full parse. *)
(* Step 73: the proof core over an already-built program,
   so the import-graph splice (whose current program is
   [Sla_import.expand_source]'s output, not a parse of one
   text) runs exactly the step-25/26 proof the single-file
   path runs. *)
let allocation_spans_of_prog ~name prog =
  try
    let pp ?(fresh = None) ?(changed = None) skeleton =
      Some
        { pp_prog = prog;
          pp_skeleton = skeleton;
          pp_fresh_section = fresh;
          pp_changed_section = changed
        }
    in
    let collides =
      List.exists
        (function
          | Sla_ast.Func f -> f.Sla_ast.fname = sentinel_fn_name
          | Sla_ast.Macro m -> m.Sla_ast.mname = sentinel_macro_name
          | _ -> false)
        prog.Sla_ast.decls
    in
    if collides then (Proof_refuse, pp None)
    else
      match skeleton_program prog ~name with
      | None -> (Proof_defer, pp (Some None))
      | Some skeleton -> (
          let sentinel = Lazy.force sentinel_prog in
          let prog' =
            { Sla_ast.decls =
                skeleton.Sla_ast.decls @ sentinel.Sla_ast.decls }
          in
          (* Extract the two function sections directly: the
             proof needs no tail prediction, and
             [partition_sa_output]'s plan audit is calibrated
             for whole lowerings, not sentinel-augmented
             skeletons. *)
          let spans =
            try
              let items =
                split_sa_output (Sla_lower.lower_program prog')
              in
              let funcs =
                List.filter_map
                  (fun it ->
                     match it.sa_kind with
                     | Sa_func n -> Some (n, it.sa_text)
                     | _ -> None)
                  items
              in
              match funcs with
              | [ (_, changed); (n, sentinel_section) ]
                when n = sentinel_fn_name ->
                  (* step 56: thread the changed section only
                     when the proof output passes both audits
                     [partition_sa_output] runs on a whole
                     lowering.  That audit is load-bearing:
                     an unused string const in the changed
                     body is invisible in its section yet
                     present in the fresh tail, and only the
                     plan audit refusing the fresh output
                     kept such shapes from splicing
                     byte-different from whole.  A proof
                     output failing either audit threads
                     nothing and the splice lowers the
                     skeleton and refuses there as before. *)
                  let fresh =
                    if
                      audit_sa_order_items items = []
                      && audit_skeleton_plan_items items = []
                    then Some changed
                    else None
                  in
                  let consts =
                    List.filter_map
                      (fun it ->
                         match it.sa_kind with
                         | Sa_const (k, c) -> Some (k, c)
                         | _ -> None)
                      items
                    |> List.sort compare
                  in
                  Some
                    ( section_counter_span changed,
                      section_counter_span sentinel_section,
                      consts, fresh, changed )
              | _ -> None
            with _ -> None
          in
          match spans with
          | Some (changed, sentinel_span, consts, fresh,
                  changed_section) ->
              ( Proof_spans (changed, sentinel_span, consts),
                pp ~fresh ~changed:(Some changed_section)
                  (Some (Some skeleton)) )
          | None ->
              if plain_skeleton_ok skeleton then
                (Proof_refuse, pp (Some (Some skeleton)))
              else (Proof_defer, pp (Some (Some skeleton))))
  with _ -> (Proof_defer, None)

let allocation_spans_of_source_uncached ?prog_override ~name
    source =
  try
    let prog =
      match prog_override with
      | Some prog -> prog
      | None -> Sla_parser.parse_source source
    in
    allocation_spans_of_prog ~name prog
  with _ -> (Proof_defer, None)

(* Layer 2b step 52: in-process memo for the proof above.
   Successive compiles in one process (watch/serve mode)
   re-ask for the previous source's proof: last round's
   current source is this round's prev.  Keep the two most
   recent (name, source) entries, keyed by exact string
   equality (never a digest: a hit must be the same text,
   not a probable one), so retention is bounded to two
   programs and a miss is just the old computation.  The
   stored preparsed program/skeleton are immutable (step
   51), so sharing them across compiles is byte-identical
   to re-parsing.  A one-shot process simply never hits
   twice and behaves exactly as step 51. *)
let allocation_spans_memo :
    (string * string * (allocation_proof * preparsed option))
    list
    ref =
  ref []

let allocation_spans_of_source ?prog_override ~name source =
  match
    List.find_opt
      (fun (n, src, _) -> n = name && src = source)
      !allocation_spans_memo
  with
  | Some (_, _, hit) -> hit
  | None ->
      let result =
        allocation_spans_of_source_uncached ?prog_override ~name
          source
      in
      allocation_spans_memo :=
        (name, source, result)
        :: (match !allocation_spans_memo with
            | first :: _ -> [ first ]
            | [] -> []);
      result

let proofs_unchanged prev_proof cur_proof =
  match (prev_proof, cur_proof) with
  | Proof_spans (a_changed, a_sentinel, a_consts),
    Proof_spans (b_changed, b_sentinel, b_consts) ->
      let min_of = function [] -> None | v :: _ -> Some v in
      let minima_eq a b =
        min_of a.span_reg = min_of b.span_reg
        && min_of a.span_label = min_of b.span_label
        && min_of a.span_macro = min_of b.span_macro
      in
      let sentinel_ok s =
        min_of s.span_reg <> None
        && min_of s.span_label <> None
        && min_of s.span_macro <> None
      in
      sentinel_ok a_sentinel && sentinel_ok b_sentinel
      && minima_eq a_changed b_changed
      && minima_eq a_sentinel b_sentinel
      && a_consts = b_consts
  | Proof_refuse, _ | _, Proof_refuse -> false
  | _ -> true

(* Step 73 strict form for the import-graph splice: both
   sides must produce [Proof_spans] with equal minima.
   The single-file path may defer to the downstream splice
   audits (a skeleton that cannot be built refuses there
   on its own); the graph path reconstructs the previous
   program, so any deferral is a refusal -- whole re-mint
   stays the answer for every unproven shape.  Returns
   the current preparsed program for the splice. *)
let start_gap_unchanged_prog ~prev_prog ~prog ~name =
  let prev_proof, _ = allocation_spans_of_prog ~name prev_prog in
  let cur_proof, cur_pp = allocation_spans_of_prog ~name prog in
  let unchanged =
    match (prev_proof, cur_proof) with
    | Proof_spans _, Proof_spans _ ->
        proofs_unchanged prev_proof cur_proof
    | _ -> false
  in
  (unchanged, cur_pp)

(* Also returns the current source's preparsed program so
   the splice need not parse it again (step 51). *)
let start_gap_unchanged ~prev_source ~source ~name =
  let prev_proof, prev_pp =
    allocation_spans_of_source ~name prev_source
  in
  (* Step 61: when the prev proof preparsed prev, try to
     stand the current program up from its decls plus a
     re-parse of the changed section only. *)
  let prog_override =
    match prev_pp with
    | Some pp ->
        reuse_prev_prog ~prev_source ~prev_prog:pp.pp_prog
          ~source ~name
    | None -> None
  in
  let cur_proof, cur_pp =
    allocation_spans_of_source ?prog_override ~name source
  in
  (proofs_unchanged prev_proof cur_proof, cur_pp)

let compile_prev_or_whole ~enabled ~prev_source ~prev_out
    ~source ~whole : string * compile_outcome =
  if not enabled then (whole (), Whole_disabled)
  else if prev_source = source then (prev_out, Cached_no_change)
  else
    match single_changed_def ~prev_source ~source with
    | Error reason -> (whole (), Whole_fallback reason)
    | Ok name ->
        let unchanged, preparsed =
          start_gap_unchanged ~prev_source ~source ~name
        in
        if unchanged then
          compile_changed_or_whole_pp ~preparsed ~enabled:true
            ~prev_out ~name ~source ~whole
        else (whole (), Whole_fallback Splice_rejected)

(* Layer 2b step 16: persist the prev pair keyed by file, and
   a gated entry a real caller (compile_to_sa) can sit behind
   SLA_DEFCACHE.  On-disk format, strict:
     "sla-defcache-prev 1 <ocaml_version>\n"
     "<src_len> <out_len> <digest_hex(src ^ out)>\n"
     <src bytes><out bytes>            (exact EOF)
   Missing file is [Prev_missing]; a foreign format/compiler
   version is [Prev_version]; any truncation, length or
   digest mismatch is [Prev_corrupt].  Every doubt falls back
   to whole lowering with the reason, never a guess.  Writes
   are atomic (temp file in the same directory + rename).
   Bump the format version whenever lowering output shape
   changes: a stale prev_out from an older compiler must
   never splice.  Cache directory: SLA_DEFCACHE_DIR, else a
   sla-defcache subdirectory of the system temp directory. *)
type prev_pair = { prev_source : string; prev_out : string }

let prev_format_version = 4 (* BL @export header + AY SA indent/jmp-next shape *)

let cache_dir_of_env () =
  match Sys.getenv_opt "SLA_DEFCACHE_DIR" with
  | Some dir when dir <> "" -> dir
  | _ -> Filename.concat (Filename.get_temp_dir_name ()) "sla-defcache"

(* Layer 2b step 20: canonical cache key.  The caller passes
   the filename as given, so the same file compiled as
   [a.sla], [./a.sla], [sub/../a.sla] or by absolute path
   used to persist four separate prev pairs that never hit
   each other.  Normalize lexically before digesting: make
   relative keys absolute against the cwd, drop [.] and
   empty components, resolve [..] against the components
   before it (clamped at the root).  Purely lexical, no
   filesystem access: symlinked aliases of one file still
   get separate pairs (a missed hit, never a wrong splice,
   since the pair is digest-checked against the source).
   A clean absolute key normalizes to itself, so pairs
   persisted by earlier steps keep hitting. *)
let canonical_key key =
  if key = "" then key
  else
    let abs =
      if Filename.is_relative key then
        Filename.concat (Sys.getcwd ()) key
      else key
    in
    let rec go acc = function
      | [] -> List.rev acc
      | ("" | ".") :: rest -> go acc rest
      | ".." :: rest -> (
          match acc with
          | _ :: acc' -> go acc' rest
          | [] -> go [] rest)
      | comp :: rest -> go (comp :: acc) rest
    in
    "/" ^ String.concat "/" (go [] (String.split_on_char '/' abs))

let prev_pair_path ~dir ~key =
  Filename.concat dir
    (Digest.to_hex (Digest.string (canonical_key key)) ^ ".prev")

let rec ensure_dir_p dir =
  if dir = "" || dir = "." || Sys.file_exists dir then ()
  else begin
    ensure_dir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755
    with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

(* SLA compiler version, carried explicitly in the envtag
   preimage as [sla_version=<v>] (AG).  Bump on every release
   and on any lowering-output change that is not already
   covered by a [prev_format_version] bump: a version change
   alone (same executable size/mtime, same switches) must
   change the envtag so pairs/entries minted by the older
   compiler are refused and re-minted, never false-hit.
   Single source (AL): the literal lives only in
   [Compiler_version] (lib/compiler_version.ml); bin/main
   derives its banner from the same constant. *)
let sla_version = Compiler_version.version

(* Cache epoch (bear 90994 alignment, muse 91006/91008):
   [sla_version] alone is a static string that may not move
   across a semantics / codegen / storage-format change, and
   an up/down-grade that preserves executable size/mtime
   would then false-hit entries minted by the other build.
   Bump [sla_cache_epoch] on every such change even when
   [sla_version] stays put.  The epoch rides the envtag
   preimage as [sla_epoch=<n>] and the persisted prev-pair /
   graph-manifest headers carry the plaintext stamp
   [sla=<version>+epoch<n>]; a missing or mismatched stamp
   is refused and re-minted, never reused. *)
let sla_cache_epoch = Compiler_version.cache_epoch

let sla_cache_tag_of version epoch =
  Compiler_version.cache_tag_of ~version ~epoch

let sla_cache_tag = Compiler_version.cache_tag

(* Layer 2b step 68 (BEAR alignment): envtag + transaction
   lock.  [envtag_sla] digests the build fingerprint (SLA
   version, OCaml version, prev format, executable size/mtime
   when stat-able) plus every environment switch that can
   change emitted SA.
   A persisted prev pair minted under a different envtag is
   refused ([Prev_envtag]) and the compile falls back to
   whole, then re-mints under the current tag (rekey by
   rewrite); textual entries are keyed with the tag, so a
   switch change orphans them instead of reusing them.
   Excluded by design: SLA_DEFCACHE / SLA_DEFCACHE_DIR /
   SLA_DEFCACHE_LOCK_TIMEOUT_MS (cache plumbing, not codegen)
   and stats/debug switches that do not change output. *)
let envtag_switches =
  [ "SLA_COPY_MARK"; "SLA_COPY_OUTLINE_MIN"; "SLA_MOVE";
    "SLA_MOVE_OUTLINE_BYTES"; "SLA_REL_OUTLINE"; "SLA_MEMCPY";
    "SLA_VGROW"; "SLA_DC_HELPER"; "SLA_DC_HELPER_MIN_COST";
    "SA_STD_PATH"; "SA_PATH" ]

let envtag_excluded =
  [ "SLA_DEFCACHE"; "SLA_DEFCACHE_DIR";
    "SLA_DEFCACHE_LOCK_TIMEOUT_MS"; "SLA_MOVE_STATS";
    "SLA_DEFCACHE_MAX_MB"; "SLA_DEFCACHE_MAX_ENTRIES";
    "SLA_DEFCACHE_EVICT_INTERVAL_S";
    "SLA_DEFCACHE_WHOLE_SA_KEEP"; "SLA_DEFCACHE_TRACE" ]

let envtag_of_pairs ~build pairs =
  let body =
    String.concat "\n"
      (build
       :: List.map
            (fun (k, v) -> k ^ "=" ^ Option.value v ~default:"<unset>")
            pairs)
  in
  Digest.to_hex (Digest.string body)

let build_fingerprint_with_version_epoch version epoch =
  let exe =
    try
      let st = Unix.stat Sys.executable_name in
      Printf.sprintf "%s:%d:%.3f" Sys.executable_name
        st.Unix.st_size st.Unix.st_mtime
    with _ -> Sys.executable_name
  in
  Printf.sprintf
    "sla_version=%s sla_epoch=%d ocaml=%s prevfmt=%d exe=%s"
    version epoch Sys.ocaml_version prev_format_version exe

let build_fingerprint_with_version version =
  build_fingerprint_with_version_epoch version sla_cache_epoch

let build_fingerprint () =
  build_fingerprint_with_version sla_version

(* Parameterised by version so a probe can mint the exact tag
   an older/newer compiler would have written (same exe and
   switches, only [sla_version=] differing) and prove the
   current compiler refuses it instead of false-hitting. *)
let envtag_sla_with_version_epoch version epoch =
  envtag_of_pairs
    ~build:(build_fingerprint_with_version_epoch version epoch)
    (List.map (fun k -> (k, Sys.getenv_opt k)) envtag_switches)

let envtag_sla_with_version version =
  envtag_sla_with_version_epoch version sla_cache_epoch

let envtag_sla () = envtag_sla_with_version sla_version

let lock_timeout_ms_of_value = function
  | Some txt -> (
      match int_of_string_opt (String.trim txt) with
      | Some n when n >= 0 -> n
      | _ -> 5000)
  | None -> 5000

let lock_timeout_ms_of_env () =
  lock_timeout_ms_of_value
    (Sys.getenv_opt "SLA_DEFCACHE_LOCK_TIMEOUT_MS")

(* [.defcache.lock] in the cache dir, flock (lockf) held for
   the whole cache transaction (load -> splice/whole ->
   refresh), 50ms poll, [timeout_ms] budget (default 5000,
   BEAR same value).  Timeout or lock failure: caller runs
   whole and neither reads nor writes the cache.  Reentrant
   per process+dir so the import path (which calls the
   prev-pair entry inside its own transaction) cannot
   self-deadlock; lockf locks are per-process, so the depth
   counter is the correct same-process guard.  Held locks
   form a stack keyed by canonical dir: nesting a different
   dir must not forget the outer entry (the old single slot
   did, and a later same-dir re-entry then F_ULOCKed the
   outer transaction's lock), spelling variants of one dir
   (trailing slash, [/.]) are the same lock, and a forked
   child inherits the stack value but not the lockf lock,
   so entries stamped with another pid are dropped. *)
let lock_stack :
    (string * int * Unix.file_descr * int) list ref =
  ref []

let canonical_lock_dir dir =
  try Unix.realpath dir
  with _ ->
    if Filename.is_relative dir then
      Filename.concat (Sys.getcwd ()) dir
    else dir

let with_defcache_lock ~dir ~timeout_ms f :
    ('a, fallback_reason) result =
  let pid = Unix.getpid () in
  lock_stack :=
    List.filter (fun (_, p, _, _) -> p = pid) !lock_stack;
  let canon =
    try
      ensure_dir_p dir;
      canonical_lock_dir dir
    with _ -> canonical_lock_dir dir
  in
  match
    List.find_opt (fun (d, _, _, _) -> d = canon) !lock_stack
  with
  | Some (_, _, _, _depth) ->
      let bump delta =
        lock_stack :=
          List.map
            (fun ((d, p, fd, n) as e) ->
              if d = canon then (d, p, fd, n + delta) else e)
            !lock_stack
      in
      bump 1;
      Fun.protect
        ~finally:(fun () -> bump (-1))
        (fun () -> Ok (f ()))
  | None -> (
      try
        ensure_dir_p dir;
        let path = Filename.concat dir ".defcache.lock" in
        let fd =
          Unix.openfile path [ Unix.O_CREAT; Unix.O_RDWR ] 0o644
        in
        let deadline =
          Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.)
        in
        let rec acquire () =
          try
            Unix.lockf fd Unix.F_TLOCK 0;
            true
          with Unix.Unix_error ((Unix.EACCES | Unix.EAGAIN), _, _) ->
            if Unix.gettimeofday () >= deadline then false
            else begin
              Unix.sleepf 0.05;
              acquire ()
            end
        in
        if not (acquire ()) then begin
          Unix.close fd;
          Error Lock_timeout
        end
        else begin
          lock_stack := (canon, pid, fd, 1) :: !lock_stack;
          Fun.protect
            ~finally:(fun () ->
              lock_stack :=
                List.filter
                  (fun (d, p, _, _) -> not (d = canon && p = pid))
                  !lock_stack;
              (try Unix.lockf fd Unix.F_ULOCK 0 with _ -> ());
              Unix.close fd)
            (fun () -> Ok (f ()))
        end
      with exn -> Error (Lock_unavailable (Printexc.to_string exn)))

(* Layer 2b step 71: cache eviction + whole-SA granularity.
   Until now nothing ever left the cache: every dep edit
   orphaned a whole-SA file, every envtag change orphaned
   textual/prev entries, and the directory grew without
   bound.  Eviction is capacity-based LRU over the files
   this module owns outright ([*.prev] pairs and
   [whole_sa/*.sa], plus stale temp files, evicted first);
   the Duck store file and the lock file are never touched
   by this layer (textual entries inside the store get
   their own sweep, step 72).
   Recency is mtime: minting/save refreshes it and a hit
   touches it, so the oldest-mtime entry is the coldest.
   Caps are env-gated plumbing (excluded from envtag):
   SLA_DEFCACHE_MAX_MB (default 1024 MiB) and
   SLA_DEFCACHE_MAX_ENTRIES (default 10000); 0 means
   unlimited for that dimension, an unparsable/negative
   value falls back to the default.  Eviction runs after a
   mint/save, throttled by a marker file to at most once
   per SLA_DEFCACHE_EVICT_INTERVAL_S seconds (default 60,
   0 = every mint) so a warm hit never pays a directory
   scan; the just-minted file is always kept.  Every step
   is best-effort: a failed stat/remove only leaves the
   cache larger, never wrong, because every entry is
   re-proved (digest/fingerprint) before reuse and a
   missing entry is an ordinary miss.
   Whole-SA granularity, deliverable subset: whole-SA
   files are named [<rootdigest>_<fulldigest>.sa] so the
   versions of one root group together; after a mint only
   the newest SLA_DEFCACHE_WHOLE_SA_KEEP versions of that
   root survive (default 2, 0 = unlimited), so a dep-edit
   re-mint retires that root's stale fingerprints without
   touching other roots.  Modelled [.sai]/[.sa] imports
   now also resolve through SA_PATH/SA_STD_PATH (mirroring
   the flattener, incl. the [sa_std/] strip) so their
   content enters the closure fingerprint: an external
   edit of a modelled surface re-mints instead of hitting
   stale SA.  Still whole-granular: any dep edit re-runs
   [whole] once; no per-definition splice of an
   audit-refused graph is claimed. *)
let evict_limit_of_value ~default = function
  | None -> default
  | Some txt -> (
      match int_of_string_opt (String.trim txt) with
      | Some n when n >= 0 -> n
      | _ -> default)

let evict_limits_of_values ~max_mb ~max_entries =
  let mb = evict_limit_of_value ~default:1024 max_mb in
  let entries =
    evict_limit_of_value ~default:10000 max_entries
  in
  ( (if mb = 0 then 0
     else min mb 1_000_000 * 1024 * 1024),
    entries )

let evict_limits_of_env () =
  evict_limits_of_values
    ~max_mb:(Sys.getenv_opt "SLA_DEFCACHE_MAX_MB")
    ~max_entries:(Sys.getenv_opt "SLA_DEFCACHE_MAX_ENTRIES")

let whole_sa_keep_of_value v =
  evict_limit_of_value ~default:2 v

let whole_sa_keep_of_env () =
  whole_sa_keep_of_value
    (Sys.getenv_opt "SLA_DEFCACHE_WHOLE_SA_KEEP")

let touch_file path =
  try
    let now = Unix.gettimeofday () in
    Unix.utimes path now now
  with _ -> ()

let contains_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    i + m <= n
    && (String.sub s i m = sub || go (i + 1))
  in
  m = 0 || go 0

type cache_entry_file = {
  cef_path : string;
  cef_size : int;
  cef_mtime : float;
  cef_tmp : bool;
}

let cache_entry_files ~dir =
  let scan sub pred =
    let d =
      if sub = "" then dir else Filename.concat dir sub
    in
    match (try Some (Sys.readdir d) with _ -> None) with
    | None -> []
    | Some names ->
        Array.to_list names
        |> List.filter_map (fun name ->
               if not (pred name) then None
               else
                 let path = Filename.concat d name in
                 try
                   let st = Unix.stat path in
                   if st.Unix.st_kind = Unix.S_REG then
                     Some
                       { cef_path = path;
                         cef_size = st.Unix.st_size;
                         cef_mtime = st.Unix.st_mtime;
                         cef_tmp = contains_sub name ".tmp" }
                   else None
                 with _ -> None)
  in
  scan ""
    (fun n ->
      Filename.check_suffix n ".prev"
      || contains_sub n ".prev.tmp."
      || Filename.check_suffix n ".graphprev"
      || contains_sub n ".graphprev.tmp.")
  @ scan "whole_sa"
      (fun n ->
        Filename.check_suffix n ".sa"
        || Filename.check_suffix n ".sa.tmp")

(* Evict coldest-first until both caps hold; returns
   (evicted, bytes_freed).  [keep] (the just-minted file)
   is never evicted, so a single entry larger than the cap
   survives its own mint and is retired by a later one. *)
let evict_cache_dir ~dir ~max_bytes ~max_entries ~keep =
  let files = cache_entry_files ~dir in
  let total =
    List.fold_left (fun a f -> a + f.cef_size) 0 files
  in
  let count = List.length files in
  let over total count =
    (max_bytes > 0 && total > max_bytes)
    || (max_entries > 0 && count > max_entries)
  in
  if not (over total count) then (0, 0)
  else
    let coldest_first =
      List.sort
        (fun a b ->
          match (a.cef_tmp, b.cef_tmp) with
          | true, false -> -1
          | false, true -> 1
          | _ -> (
              match compare a.cef_mtime b.cef_mtime with
              | 0 -> String.compare a.cef_path b.cef_path
              | c -> c))
        files
    in
    let rec go total count evicted freed = function
      | [] -> (evicted, freed)
      | f :: rest ->
          if not (over total count) then (evicted, freed)
          else if Some f.cef_path = keep then
            go total count evicted freed rest
          else
            match (try Sys.remove f.cef_path; true
                   with _ -> false)
            with
            | true ->
                go (total - f.cef_size) (count - 1)
                  (evicted + 1) (freed + f.cef_size) rest
            | false -> go total count evicted freed rest
    in
    go total count 0 0 coldest_first

let evict_interval_of_env () =
  evict_limit_of_value ~default:60
    (Sys.getenv_opt "SLA_DEFCACHE_EVICT_INTERVAL_S")

(* Throttle gate shared by the file eviction (step 71) and
   the Duck/textual eviction (step 72): true at most once
   per interval per marker (interval 0 = every time); a due
   check refreshes/creates the marker.  Separate markers so
   one layer's sweep never consumes the other's slot. *)
let evict_due ~dir ~marker_name =
  let interval = evict_interval_of_env () in
  let marker = Filename.concat dir marker_name in
  let due =
    interval = 0
    ||
    match (try Some (Unix.stat marker) with _ -> None) with
    | None -> true
    | Some st ->
        Unix.gettimeofday () -. st.Unix.st_mtime
        >= float_of_int interval
  in
  if due then begin
    touch_file marker;
    (* a missing marker file is created by the touch
       attempt only if it exists; create it explicitly *)
    if not (Sys.file_exists marker) then
      try close_out (open_out_bin marker) with _ -> ()
  end;
  due

(* Layer 2b step 73: cross-layer unified budget.  Steps
   71/72 each applied the full caps to their own layer, so
   the cache could reach ~2x MAX_MB (files + textual).
   The caps are now one budget over both layers: the
   unified sweep in [Textual_entry_store.evict_unified]
   (run where the store is open, the import path) evicts
   globally coldest across layers until the combined
   bytes/entries fit.  This file-only sweep (prev-pair
   save, no store open -- opening Duck here could race the
   import path's already-open store and resurrect evicted
   rows at its close) charges the Duck store file's size
   against the byte budget by stat alone: conservative
   (the file also holds defs/edges/meta overhead), so the
   file layer shrinks to fit what the textual layer
   leaves.  The entries dimension is unified only at the
   unified sweep; here it stays file-only.  A Duck file
   alone over budget leaves a 1-byte file budget: every
   file but [keep] is evictable, which is the budget
   speaking, not a malfunction. *)
let duck_store_bytes ~dir =
  try
    (Unix.stat (Filename.concat dir "sla_defcache.duck"))
      .Unix.st_size
  with _ -> 0

let maybe_evict_cache ~dir ~keep =
  try
    if evict_due ~dir ~marker_name:".defcache.evict" then begin
      let max_bytes, max_entries = evict_limits_of_env () in
      let max_bytes =
        if max_bytes <= 0 then max_bytes
        else max 1 (max_bytes - duck_store_bytes ~dir)
      in
      ignore
        (evict_cache_dir ~dir ~max_bytes ~max_entries ~keep)
    end
  with _ -> ()

(* Retire all but the newest [keep_n] whole-SA versions of
   the root [keep_path] belongs to (same [<rootdigest>_]
   prefix); legacy unprefixed files are left to the global
   cap.  Returns how many were removed. *)
let prune_whole_sa_versions ~cache_dir ~keep_path ~keep_n =
  if keep_n <= 0 then 0
  else
    try
      let base = Filename.basename keep_path in
      match String.index_opt base '_' with
      | None -> 0
      | Some i ->
          let prefix = String.sub base 0 (i + 1) in
          let dir = Filename.concat cache_dir "whole_sa" in
          let versions =
            cache_entry_files ~dir:cache_dir
            |> List.filter (fun f ->
                   Filename.dirname f.cef_path = dir
                   && Filename.check_suffix f.cef_path ".sa"
                   && contains_sub
                        (Filename.basename f.cef_path) prefix
                   && String.length
                        (Filename.basename f.cef_path)
                      > i
                   && String.sub
                        (Filename.basename f.cef_path) 0 (i + 1)
                      = prefix)
            |> List.sort (fun a b ->
                   if a.cef_path = keep_path then -1
                   else if b.cef_path = keep_path then 1
                   else compare b.cef_mtime a.cef_mtime)
          in
          let rec drop n = function
            | [] -> 0
            | f :: rest ->
                if n > 0 then drop (n - 1) rest
                else
                  (match
                     (try Sys.remove f.cef_path; true
                      with _ -> false)
                   with
                   | true -> 1 + drop 0 rest
                   | false -> drop 0 rest)
          in
          drop keep_n versions
    with _ -> 0

(* Layer 2b step 19: the temp file is per-process.  A shared
   [path ^ ".tmp"] let two concurrent compiles of the same
   file interleave writes into one temp and rename a torn
   pair into place (the digest would catch it next load and
   fall back, but the cache would churn); a pid-suffixed temp
   keeps each writer's bytes private until its atomic rename,
   last rename wins with a whole pair either way.  A failed
   write removes its own temp instead of leaving it behind. *)
let save_prev_pair ~dir ~key ~source ~out =
  ensure_dir_p dir;
  let path = prev_pair_path ~dir ~key in
  let tmp =
    Printf.sprintf "%s.tmp.%d" path (Unix.getpid ())
  in
  let oc = open_out_bin tmp in
  (try
     Printf.fprintf oc "sla-defcache-prev %d %s %s sla=%s\n%d %d %s\n"
       prev_format_version Sys.ocaml_version (envtag_sla ())
       sla_cache_tag
       (String.length source) (String.length out)
       (Digest.to_hex (Digest.string (source ^ out)));
     output_string oc source;
     output_string oc out;
     close_out oc
   with exn ->
     close_out_noerr oc;
     (try Sys.remove tmp with _ -> ());
     raise exn);
  Unix.rename tmp path;
  maybe_evict_cache ~dir ~keep:(Some path)

let load_prev_pair ~dir ~key : (prev_pair, fallback_reason) result =
  let path = prev_pair_path ~dir ~key in
  if not (Sys.file_exists path) then Error Prev_missing
  else
    try
      let ic = open_in_bin path in
      let data =
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic))
      in
      let corrupt msg = Error (Prev_corrupt msg) in
      match String.index_opt data '\n' with
      | None -> corrupt "no header"
      | Some nl1 -> (
          let header = String.sub data 0 nl1 in
          let want_prefix =
            Printf.sprintf "sla-defcache-prev %d %s "
              prev_format_version Sys.ocaml_version
          in
          let plen = String.length want_prefix in
          if
            String.length header <= plen
            || String.sub header 0 plen <> want_prefix
          then Error (Prev_version header)
          else if
            String.sub header plen (String.length header - plen)
            <> envtag_sla () ^ " sla=" ^ sla_cache_tag
          then
            Error
              (Prev_envtag
                 (String.sub header plen
                    (String.length header - plen)))
          else
            match
              String.index_from_opt data (nl1 + 1) '\n'
            with
            | None -> corrupt "no lengths"
            | Some nl2 -> (
                let meta =
                  String.sub data (nl1 + 1) (nl2 - nl1 - 1)
                in
                match String.split_on_char ' ' meta with
                | [ src_len_s; out_len_s; digest ] -> (
                    match
                      ( int_of_string_opt src_len_s,
                        int_of_string_opt out_len_s )
                    with
                    | Some src_len, Some out_len
                      when src_len >= 0 && out_len >= 0 ->
                        let body_start = nl2 + 1 in
                        if
                          String.length data - body_start
                          <> src_len + out_len
                        then corrupt "length mismatch"
                        else
                          let prev_source =
                            String.sub data body_start src_len
                          in
                          let prev_out =
                            String.sub data
                              (body_start + src_len) out_len
                          in
                          if
                            Digest.to_hex
                              (Digest.string
                                 (prev_source ^ prev_out))
                            <> digest
                          then corrupt "digest mismatch"
                          else begin
                            touch_file path;
                            Ok { prev_source; prev_out }
                          end
                    | _ -> corrupt "bad lengths")
                | _ -> corrupt "bad meta"))
    with exn -> Error (Prev_corrupt (Printexc.to_string exn))

(* Gated cached entry: disabled runs [whole] untouched and
   reads/writes no cache at all (default path byte-for-byte
   the old one).  Enabled loads the persisted pair for [key]:
   missing/corrupt/version falls back to [whole] once with
   that reason; a loaded pair goes through step 15 detection
   + splice (exact no-change returns the persisted output,
   step 17).  After a splice or whole fallback the pair is
   refreshed to the current source/output; a failed refresh
   is swallowed (the output is already correct, the next run
   just falls back again).
   Layer 2b step 18: a cached no-change skips the refresh.
   The pair on disk already holds exactly this source/output
   (it was just loaded and digest-checked), so rewriting it
   only churns mtime/inode and risks clobbering a newer pair
   a concurrent compile may have stored since the load; if
   the file vanished meanwhile, the next run falls back to
   whole and heals, same as a failed refresh.
   If [whole] raises, nothing is written. *)
let compile_cached_or_whole ~enabled ~dir ~key ~source ~whole :
    string * compile_outcome =
  if not enabled then (whole (), Whole_disabled)
  else
    match
      with_defcache_lock ~dir
        ~timeout_ms:(lock_timeout_ms_of_env ())
        (fun () ->
          let out, outcome =
            match load_prev_pair ~dir ~key with
            | Error reason -> (whole (), Whole_fallback reason)
            | Ok { prev_source; prev_out } ->
                compile_prev_or_whole ~enabled:true ~prev_source
                  ~prev_out ~source ~whole
          in
          (match outcome with
           | Cached_no_change -> ()
           | Spliced | Whole_disabled | Whole_fallback _ ->
               (try save_prev_pair ~dir ~key ~source ~out
                with _ -> ()));
          (out, outcome))
    with
    | Ok result -> result
    | Error reason -> (whole (), Whole_fallback reason)

(* True when the source carries an [@import] definition:
   such a source is not the expanded text a splice needs, so
   the wired caller keeps it on the whole path. *)
let has_import source =
  List.exists
    (fun d -> d.kind = Import)
    (split_definitions source)

(* Layer 2b step 28: [@import] expanded-source caching design.
   The wired caller excludes imports because the splice needs
   expanded text and [Sla_import.expand_source] produces an
   AST, not text: seeded parse with the union type surface of
   the whole graph, declarations spliced at each import point
   with each canonical path merged once (diamond/cycle dedup),
   imported [@test] declarations stripped, [.sai] extern lines
   and modelled [.sa]/[.sai] surfaces synthesised as
   declarations with re-distincted spans.  No textual
   concatenation is known byte-equivalent to that today, so
   this step wires nothing and only lays the pure groundwork
   a later step must audit against [expand_source] before any
   import source may enter the cache:

   - [import_paths]: the literal paths a source names, in
     source order, duplicates kept (dedup is the expander's
     canonical-path business, not the manifest's).
   - [import_eligibility]: only an all-[.sla] import set is
     even a candidate for textual expansion; [.sai]/[.sal]/
     [.sa]/extensionless surfaces carry synthesised or
     modelled declarations and stay refused by name.
   - [expanded_fingerprint]: order-independent digest of the
     root source plus every transitive dependency's
     (path, content) pair.  A persisted pair for an import
     source is only reusable when this fingerprint matches,
     so a dependency edit under an unchanged root can never
     hit the step-17 no-change shortcut or a stale splice.
     Path is part of the digest: same content reached under
     a different path is a different expansion (relative
     imports inside it resolve differently).
   Next step: textual-expansion equivalence audit for the
   [.sla]-only subset (diamond dedup, [@test] stripping,
   surface-union vs concatenation, span/mono-key effects),
   whole fallback on any doubt; eligibility alone never
   enables the cache. *)
let import_paths source =
  List.filter_map
    (fun d ->
       if d.kind <> Import then None
       else
         let prefix = "@import:" in
         let n = String.length d.name and m = String.length prefix in
         if n > m && String.sub d.name 0 m = prefix then
           (* duplicate definitions carry a [#n] suffix *)
           let raw = String.sub d.name m (n - m) in
           let rn = String.length raw in
           let rec digits i =
             i < rn && raw.[i] >= '0' && raw.[i] <= '9'
             && (i + 1 = rn || digits (i + 1))
           in
           let rec find_hash i =
             if i >= rn then None
             else if raw.[i] = '#' && i + 1 < rn && digits (i + 1)
             then Some i
             else find_hash (i + 1)
           in
           Some
             (match find_hash 0 with
              | Some i -> String.sub raw 0 i
              | None -> raw)
         else Some "")
    (split_definitions source)

type import_eligibility =
  | No_import
  | Sla_only
  | Refused_imports of string list

let import_eligibility source =
  match import_paths source with
  | [] -> No_import
  | paths ->
      let refused =
        List.filter
          (fun p ->
             let n = String.length p in
             not (n > 4 && String.sub p (n - 4) 4 = ".sla"))
          paths
      in
      if refused = [] then Sla_only else Refused_imports refused

let expanded_fingerprint ~root ~deps =
  let dep_lines =
    List.map (fun (path, content) -> path ^ "\000" ^ hash_of content) deps
    |> List.sort String.compare
  in
  hash_of
    (hash_of root ^ "\n" ^ String.concat "\n" dep_lines)

(* Layer 2b step 29: textual-expansion equivalence audit.
   [Sla_import.expand_source] is not concatenation, even for
   the [.sla]-only subset step 28 let through:

   - each canonical path is merged once, so a diamond or a
     repeated import contributes its declarations once;
     concatenation would duplicate them;
   - imported [@test] declarations are stripped, root ones
     kept; concatenation keeps both;
   - every file is parsed seeded with the union type surface
     of the whole graph, so a dependency may name a type the
     root (or a sibling dependency) defines, and root
     declarations before an import may name dependency types;
     concatenation in import order has neither in scope yet;
   - nested imports resolve relative to the importing file
     and dedup across the graph, which flat concatenation of
     the root's direct dependencies does not reproduce.

   [textual_expansion_audit] names each of those divergences
   it can see textually, plus manifest mismatches (an import
   with no supplied dependency, a supplied dependency nothing
   imports, a dependency supplied twice) and top-level name
   collisions across the graph (span/monomorphization keys
   differ between seeded splice and concatenation, so a
   shared name is refused rather than reasoned about; this
   also refuses same-file overloads, conservatively).
   [Textual_candidate] means only "no divergence found": it
   never enables the cache by itself.  A later step must
   still probe candidate shapes byte-for-byte against
   [expand_source] lowering before any import source may
   enter the cache, whole fallback on any doubt. *)
type textual_blocker =
  | Target_conditional of string
      (* face7: a dep carries [@target-begin] blocks; raw-text
         concatenation/splice would keep both variants, while
         expand_source materializes one -- refuse and let the
         whole route compile it *)
  | Non_sla_import of string
  | Duplicate_import of string
  | Missing_dep of string
  | Extra_dep of string
  | Duplicate_dep of string
  | Nested_import of string
  | Imported_test of string
  | Import_after_decls
  | Name_collision of string
  | Surface_union_use of string

type textual_audit =
  | Textual_candidate
  | Textual_refused of textual_blocker list

let textual_expansion_audit ~root ~deps =
  let blockers = ref [] in
  let add b = blockers := b :: !blockers in
  let uniq xs =
    List.fold_left
      (fun acc x -> if List.mem x acc then acc else acc @ [ x ])
      [] xs
  in
  let root_paths = import_paths root in
  let dep_paths = List.map fst deps in
  if Sla_decl_target.contains_target_blocks root then
    add (Target_conditional "<root>");
  List.iter
    (fun (p, src) ->
       if Sla_decl_target.contains_target_blocks src then
         add (Target_conditional p))
    deps;
  (match import_eligibility root with
   | Refused_imports refused ->
       List.iter (fun p -> add (Non_sla_import p)) refused
   | No_import | Sla_only -> ());
  List.iter
    (fun p ->
       if List.length (List.filter (( = ) p) root_paths) > 1 then
         add (Duplicate_import p))
    (uniq root_paths);
  List.iter
    (fun p ->
       if not (List.mem p dep_paths) then add (Missing_dep p))
    (uniq root_paths);
  List.iter
    (fun p ->
       if not (List.mem p root_paths) then add (Extra_dep p);
       if List.length (List.filter (( = ) p) dep_paths) > 1 then
         add (Duplicate_dep p))
    (uniq dep_paths);
  let root_defs = split_definitions root in
  let seen_decl = ref false in
  let import_late = ref false in
  List.iter
    (fun d ->
       match d.kind with
       | Preamble -> ()
       | Import -> if !seen_decl then import_late := true
       | _ -> seen_decl := true)
    root_defs;
  if !import_late then add Import_after_decls;
  let base_name name =
    match String.index_opt name '#' with
    | Some i -> String.sub name 0 i
    | None -> name
  in
  let named_defs defs =
    List.filter_map
      (fun d ->
         match d.kind with
         | Preamble | Import | Test -> None
         | _ -> Some (base_name d.name, d.kind))
      defs
  in
  let dep_defs =
    List.map (fun (p, src) -> (p, split_definitions src)) deps
  in
  let all_names =
    List.map fst (named_defs root_defs)
    @ List.concat_map (fun (_, defs) -> List.map fst (named_defs defs))
        dep_defs
  in
  List.iter
    (fun n ->
       if List.length (List.filter (( = ) n) all_names) > 1 then
         add (Name_collision n))
    (uniq all_names);
  let type_names defs =
    List.filter_map
      (fun (n, k) ->
         match k with
         | Struct | Enum | Type_alias | Trait -> Some n
         | _ -> None)
      (named_defs defs)
  in
  let mentions src name =
    let n = String.length src and m = String.length name in
    let rec go i =
      if i + m > n then false
      else if
        String.sub src i m = name
        && (i = 0 || not (is_ident_char src.[i - 1]))
        && (i + m = n || not (is_ident_char src.[i + m]))
      then true
      else go (i + 1)
    in
    m > 0 && go 0
  in
  List.iter
    (fun (path, src) ->
       let defs = List.assoc path dep_defs in
       if has_import src then add (Nested_import path);
       if List.exists (fun d -> d.kind = Test) defs then
         add (Imported_test path);
       let own_types = type_names defs in
       let foreign_types =
         type_names root_defs
         @ List.concat_map
             (fun (p, ds) -> if p = path then [] else type_names ds)
             dep_defs
       in
       List.iter
         (fun t ->
            if (not (List.mem t own_types)) && mentions src t then
              add (Surface_union_use t))
         (uniq foreign_types))
    deps;
  match List.rev !blockers with
  | [] -> Textual_candidate
  | bs -> Textual_refused bs

(* Layer 2b step 30: candidate-shape byte-equivalence probe.
   Step 29's audit only says "no textual divergence found";
   this step builds the candidate concatenation (each root
   [@import] section replaced in place by its dependency
   source, everything else verbatim) and compares, byte for
   byte, the SA lowered from that text against the SA the
   caller lowered through [Sla_import.expand_source].
   Callback-shaped so this module keeps no dependency on the
   frontend/importer (the frontend depends on this module).
   Verdicts: refused shapes never reach the compiler; a
   compiler exception is [Probe_error], never equality; a
   mismatch names the first differing byte offset.  Even
   [Probe_byte_equal] enables nothing by itself: it is
   evidence for the shapes probed, and a later step must
   still decide which shape class may enter the cache, whole
   fallback on any doubt. *)
let textual_expansion ~root ~deps =
  match textual_expansion_audit ~root ~deps with
  | Textual_refused _ -> None
  | Textual_candidate ->
      let paths = import_paths root in
      let buf = Buffer.create (String.length root + 1024) in
      let pending = ref paths in
      List.iter
        (fun d ->
           if d.kind = Import then begin
             match !pending with
             | path :: rest ->
                 pending := rest;
                 Buffer.add_string buf (List.assoc path deps);
                 Buffer.add_char buf '\n'
             | [] -> Buffer.add_string buf d.section
           end
           else Buffer.add_string buf d.section)
        (split_definitions root);
      Some (Buffer.contents buf)

type textual_probe =
  | Probe_byte_equal
  | Probe_byte_diff of int (* first differing byte offset *)
  | Probe_refused of textual_blocker list
  | Probe_error of string

let first_diff_offset a b =
  let n = min (String.length a) (String.length b) in
  let rec go i =
    if i >= n then if String.length a = String.length b then None else Some n
    else if a.[i] <> b.[i] then Some i
    else go (i + 1)
  in
  go 0

let textual_byte_probe ~root ~deps ~expanded_sa ~compile_textual =
  match textual_expansion_audit ~root ~deps with
  | Textual_refused bs -> Probe_refused bs
  | Textual_candidate -> (
      match textual_expansion ~root ~deps with
      | None -> Probe_error "candidate audit but no expansion"
      | Some text -> (
          try
            let textual_sa = compile_textual text in
            match first_diff_offset expanded_sa textual_sa with
            | None -> Probe_byte_equal
            | Some i -> Probe_byte_diff i
          with exn -> Probe_error (Printexc.to_string exn)))

(* Layer 2b step 31: cache-entry gate for textual expansion.
   An entry may be minted only from a fresh [Probe_byte_equal]
   on the exact root+deps presented, and it carries the
   step-28 [expanded_fingerprint] of that same graph.  Reuse
   requires the fingerprint to match the presented graph and
   the audit to still be a candidate; any mismatch, refusal,
   diff or compiler error mints/reuses nothing (whole
   fallback).  The entry is still not wired into assemble:
   minting proves this graph, not a shape class. *)
type textual_cache_entry = {
  entry_fingerprint : string;
  entry_source : string;
}

let textual_cache_entry ~root ~deps ~expanded_sa ~compile_textual =
  match textual_byte_probe ~root ~deps ~expanded_sa ~compile_textual with
  | Probe_byte_equal -> (
      match textual_expansion ~root ~deps with
      | Some source ->
          Some
            { entry_fingerprint = expanded_fingerprint ~root ~deps;
              entry_source = source }
      | None -> None)
  | Probe_byte_diff _ | Probe_refused _ | Probe_error _ -> None

let textual_entry_reusable entry ~root ~deps =
  entry.entry_fingerprint = expanded_fingerprint ~root ~deps
  && textual_expansion_audit ~root ~deps = Textual_candidate
  && textual_expansion ~root ~deps = Some entry.entry_source

(* ---------- replaceable storage (backend STORE pattern) ---------- *)

module type STORE = sig
  type t
  val name : string
  val open_store : string -> t
  (* (name, hash) for every stored definition *)
  val hashes : t -> (string * string) list
  (* sections for the requested names that are present *)
  val fetch : t -> string list -> (string * string) list
  (* direct reverse dependents of the given names, per stored edges *)
  val reverse_dependents : t -> string list -> string list
  (* upsert [defs] and replace their outgoing [edges];
     drop [deleted] definitions and their outgoing edges.
     Edges INTO a deleted definition stay: they are what
     invalidates its dependents on the next plan. *)
  val store :
    t -> defs:def list -> edges:edge list -> deleted:string list -> unit
  val get_meta : t -> string -> string option
  val set_meta : t -> (string * string) list -> unit
  (* every (key, value) meta row; step-72 textual eviction
     enumerates through this, never a backend table name *)
  val meta_entries : t -> (string * string) list
  val delete_meta : t -> string list -> unit
  val close : t -> unit
end

let ensure_dir dir =
  try Unix.mkdir dir 0o755
  with Unix.Unix_error (Unix.EEXIST, _, _) -> ()

module Duck_store : STORE = struct
  type t = { db : Duck_db.db; path : string; mutable dirty : bool }
  let name = "duck"

  let die = function Ok x -> x | Error e -> failwith ("duck-db: " ^ e)

  let open_store dir =
    ensure_dir dir;
    let path = Filename.concat dir "sla_defcache.duck" in
    let db =
      if Sys.file_exists path then die (Duck_db.load path)
      else Duck_db.open_db ()
    in
    let have = Duck_db.table_names db in
    let ensure_table name cols idx =
      if not (List.mem name have) then begin
        die (Duck_db.create_table db name cols);
        List.iter (fun c -> die (Duck_db.create_index db name c)) idx
      end
    in
    ensure_table "sla_defs" [ "name"; "hash"; "section" ] [ "name" ];
    ensure_table "sla_edges" [ "src"; "dst"; "kind" ] [ "dst"; "src" ];
    ensure_table "sla_meta" [ "k"; "v" ] [ "k" ];
    { db; path; dirty = false }

  let text = function Duck_db.Text s -> s | _ -> ""

  let hashes t =
    List.map
      (fun row -> (text (List.nth row 0), text (List.nth row 1)))
      (die (Duck_db.select_all t.db "sla_defs"))

  let fetch t names =
    let rows =
      die (Duck_db.lookup_many_by t.db "sla_defs" "name"
             (List.map (fun n -> Duck_db.Text n) names))
    in
    List.concat_map
      (List.map (fun row -> (text (List.nth row 0), text (List.nth row 2))))
      rows

  let reverse_dependents t names =
    let rows =
      die (Duck_db.lookup_many_by t.db "sla_edges" "dst"
             (List.map (fun n -> Duck_db.Text n) names))
    in
    List.concat_map (List.map (fun row -> text (List.nth row 0))) rows

  let store t ~defs ~edges ~deleted =
    let touched = List.map (fun d -> d.name) defs @ deleted in
    let touched_set : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    List.iter (fun n -> Hashtbl.replace touched_set n ()) touched;
    if deleted <> [] then begin
      let del_set : (string, unit) Hashtbl.t = Hashtbl.create 16 in
      List.iter (fun n -> Hashtbl.replace del_set n ()) deleted;
      ignore
        (die (Duck_db.delete_where t.db "sla_defs" (fun row ->
                 Hashtbl.mem del_set (text (List.nth row 0)))))
    end;
    if touched <> [] then
      ignore
        (die (Duck_db.delete_where t.db "sla_edges" (fun row ->
                 Hashtbl.mem touched_set (text (List.nth row 0)))));
    if defs <> [] then
      ignore
        (die (Duck_db.upsert_changed_rows t.db "sla_defs" "name"
                (List.map
                   (fun d ->
                      [ Duck_db.Text d.name; Duck_db.Text d.hash;
                        Duck_db.Text d.section ])
                   defs)));
    List.iter
      (fun e ->
         die (Duck_db.insert t.db "sla_edges"
                [ Duck_db.Text e.src; Duck_db.Text e.dst;
                  Duck_db.Text (edge_kind_name e.ekind) ]))
      edges;
    t.dirty <- true

  let get_meta t k =
    match
      die (Duck_db.lookup_many_by t.db "sla_meta" "k" [ Duck_db.Text k ])
    with
    | [ row :: _ ] -> Some (text (List.nth row 1))
    | _ -> None

  let set_meta t kvs =
    if kvs <> [] then begin
      ignore
        (die (Duck_db.upsert_changed_rows t.db "sla_meta" "k"
                (List.map
                   (fun (k, v) -> [ Duck_db.Text k; Duck_db.Text v ])
                   kvs)));
      t.dirty <- true
    end

  let meta_entries t =
    List.map
      (fun row -> (text (List.nth row 0), text (List.nth row 1)))
      (die (Duck_db.select_all t.db "sla_meta"))

  let delete_meta t keys =
    if keys <> [] then begin
      let del_set : (string, unit) Hashtbl.t = Hashtbl.create 16 in
      List.iter (fun k -> Hashtbl.replace del_set k ()) keys;
      ignore
        (die (Duck_db.delete_where t.db "sla_meta" (fun row ->
                 Hashtbl.mem del_set (text (List.nth row 0)))));
      t.dirty <- true
    end

  (* batched persistence: one save per assemble, at close *)
  let close t =
    if t.dirty then begin
      die (Duck_db.save t.db t.path);
      t.dirty <- false
    end
end

(* Non-duck backend proving the interface is replaceable:
   whole-state Marshal file.  Deliberately naive (rewrites all
   state per store); it is a correctness witness, not a
   performance contender. *)
module File_store : STORE = struct
  type state = {
    defs : (string * string * string) list; (* name, hash, section *)
    edges : (string * string * string) list;
    meta : (string * string) list;
  }
  type t = { path : string; mutable state : state; mutable dirty : bool }
  let name = "file"

  let open_store dir =
    ensure_dir dir;
    let path = Filename.concat dir "sla_defcache.marshal" in
    let state =
      if Sys.file_exists path then begin
        let ic = open_in_bin path in
        let s : state = Marshal.from_channel ic in
        close_in ic;
        s
      end
      else { defs = []; edges = []; meta = [] }
    in
    { path; state; dirty = false }

  let hashes t = List.map (fun (n, h, _) -> (n, h)) t.state.defs

  let fetch t names =
    let want : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    List.iter (fun n -> Hashtbl.replace want n ()) names;
    List.filter_map
      (fun (n, _, s) -> if Hashtbl.mem want n then Some (n, s) else None)
      t.state.defs

  let reverse_dependents t names =
    let want : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    List.iter (fun n -> Hashtbl.replace want n ()) names;
    List.filter_map
      (fun (src, dst, _) -> if Hashtbl.mem want dst then Some src else None)
      t.state.edges

  let store t ~defs ~edges ~deleted =
    let drop : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    List.iter (fun d -> Hashtbl.replace drop d.name ()) defs;
    List.iter (fun n -> Hashtbl.replace drop n ()) deleted;
    let kept_defs =
      List.filter (fun (n, _, _) -> not (Hashtbl.mem drop n)) t.state.defs
    in
    let kept_edges =
      List.filter (fun (src, _, _) -> not (Hashtbl.mem drop src)) t.state.edges
    in
    t.state <-
      { t.state with
        defs =
          kept_defs
          @ List.map (fun d -> (d.name, d.hash, d.section)) defs;
        edges =
          kept_edges
          @ List.map (fun e -> (e.src, e.dst, edge_kind_name e.ekind)) edges };
    t.dirty <- true

  let get_meta t k = List.assoc_opt k t.state.meta

  let set_meta t kvs =
    let keys = List.map fst kvs in
    t.state <-
      { t.state with
        meta =
          List.filter (fun (k, _) -> not (List.mem k keys)) t.state.meta
          @ kvs };
    t.dirty <- true

  let meta_entries t = t.state.meta

  let delete_meta t keys =
    if keys <> [] then begin
      t.state <-
        { t.state with
          meta =
            List.filter
              (fun (k, _) -> not (List.mem k keys))
              t.state.meta };
      t.dirty <- true
    end

  let close t =
    if t.dirty then begin
      let tmp = t.path ^ ".tmp" in
      let oc = open_out_bin tmp in
      Marshal.to_channel oc t.state [];
      close_out oc;
      Unix.rename tmp t.path;
      t.dirty <- false
    end
end

(* Layer 2b step 32: persist/reload a textual cache entry.
   Encoding is length-prefixed and strictly consumed: any
   truncation, trailing bytes, bad magic or non-numeric length
   decodes to [None] (whole fallback, never a partial entry).
   A reloaded entry is not trusted on its own: reuse still
   goes through [textual_entry_reusable] against the presented
   root+deps, so a stale or forged entry cannot bypass the
   fingerprint/audit/source checks.  Still not wired into
   assemble. *)
let textual_entry_encode entry =
  Printf.sprintf "SLATXE1\n%d\n%s%d\n%s"
    (String.length entry.entry_fingerprint)
    entry.entry_fingerprint
    (String.length entry.entry_source)
    entry.entry_source

let textual_entry_decode s =
  let n = String.length s in
  let magic = "SLATXE1\n" in
  let mlen = String.length magic in
  if n < mlen || String.sub s 0 mlen <> magic then None
  else
    let read_len pos =
      let rec scan i =
        if i >= n then None
        else if s.[i] = '\n' then
          let txt = String.sub s pos (i - pos) in
          (match int_of_string_opt txt with
           | Some len when len >= 0 && string_of_int len = txt ->
               Some (len, i + 1)
           | _ -> None)
        else if s.[i] >= '0' && s.[i] <= '9' then scan (i + 1)
        else None
      in
      if pos >= n then None else scan pos
    in
    match read_len mlen with
    | None -> None
    | Some (flen, p1) ->
        if flen = 0 || p1 + flen > n then None
        else
          let fingerprint = String.sub s p1 flen in
          (match read_len (p1 + flen) with
           | None -> None
           | Some (slen, p2) ->
               if p2 + slen <> n then None
               else
                 Some
                   { entry_fingerprint = fingerprint;
                     entry_source = String.sub s p2 slen })

module Textual_entry_store (S : STORE) = struct
  let meta_key = "textual_entry_v1"

  (* Layer 2b step 72: Duck/textual eviction, same LRU
     discipline as the step-71 file eviction.  Until now
     textual entries in the store never left: every envtag
     change orphaned a generation under new digests and the
     store grew without bound (the file caps never saw it).
     Each entry now carries a companion [<key>#lru] meta row
     holding its last mint/hit time; save stamps it, a
     successful load re-stamps it at most once per evict
     interval (a hit inside the interval writes nothing, so
     the warm path does not dirty the store every compile;
     interval 0 = stamp every hit).  Entries minted before
     step 72 have no companion and read as time 0: coldest,
     evicted first, which is exactly the orphaned-generation
     cleanup wanted -- unless hit first, which stamps them
     current.  Eviction reuses the step-71 caps
     (SLA_DEFCACHE_MAX_MB / SLA_DEFCACHE_MAX_ENTRIES, same
     parsing, 0 = unlimited per dimension) applied to the
     textual entries as their own dimension (bytes = key +
     value + companion key + value), coldest first, the
     [keep] entry (the root being compiled) never evicted,
     non-textual meta rows never touched.  A missing entry
     is an ordinary miss (re-mint), so eviction can only
     cost a recompile, never correctness.  [sla_defs] /
     [sla_edges] rows are not evicted: no production path
     writes them today. *)
  let lru_key_of k = k ^ "#lru"

  let is_lru_key k =
    let suffix = "#lru" in
    String.length k > String.length suffix
    && String.sub k
         (String.length k - String.length suffix)
         (String.length suffix)
       = suffix

  let is_textual_key k =
    (k = meta_key
     || (String.length k > String.length meta_key + 1
         && String.sub k 0 (String.length meta_key + 1)
            = meta_key ^ ":"))
    && not (is_lru_key k)

  let stamp store k =
    S.set_meta store
      [ (lru_key_of k,
         Printf.sprintf "%.3f" (Unix.gettimeofday ())) ]

  let save store entry =
    S.set_meta store
      [ (meta_key, textual_entry_encode entry) ];
    stamp store meta_key

  let maybe_touch store k =
    try
      let now = Unix.gettimeofday () in
      let stale =
        match S.get_meta store (lru_key_of k) with
        | None -> true
        | Some txt -> (
            match float_of_string_opt (String.trim txt) with
            | Some ts ->
                now -. ts
                >= float_of_int (evict_interval_of_env ())
            | None -> true)
      in
      if stale then stamp store k
    with _ -> ()

  let load store =
    match S.get_meta store meta_key with
    | None -> None
    | Some encoded -> (
        match textual_entry_decode encoded with
        | Some _ as hit ->
            maybe_touch store meta_key;
            hit
        | None -> None)

  (* Layer 2b step 36: per-root keying.  The step-32 slot holds
     one entry total, so two import roots sharing a cache
     directory would evict each other every compile.  Keyed
     entries live under a digest of the canonical root path
     (step 20 normalization, so [./a.sla] and [a.sla] share);
     the unkeyed slot above stays for the step-33 witness. *)
  let meta_key_for key =
    meta_key ^ ":"
    ^ Digest.to_hex
        (Digest.string (canonical_key key ^ "\n" ^ envtag_sla ()))

  let save_keyed store key entry =
    let k = meta_key_for key in
    S.set_meta store [ (k, textual_entry_encode entry) ];
    stamp store k

  let load_keyed store key =
    let k = meta_key_for key in
    match S.get_meta store k with
    | None -> None
    | Some encoded -> (
        match textual_entry_decode encoded with
        | Some _ as hit ->
            maybe_touch store k;
            hit
        | None -> None)

  (* Evict coldest textual entries until both caps hold;
     returns (evicted, bytes_freed).  Companion rows of
     evicted entries go with them; a companion whose entry
     is already gone is orphan litter and is deleted (not
     counted as an entry) whenever a sweep runs. *)
  (* [(key, bytes, lru_time)] per textual entry plus orphan
     companion keys; shared by the textual-only sweep and
     the step-73 unified sweep so both layers measure a
     textual entry identically. *)
  let textual_entries store =
    let rows = S.meta_entries store in
    let lru_of k =
      match List.assoc_opt (lru_key_of k) rows with
      | Some txt -> (
          match float_of_string_opt (String.trim txt) with
          | Some ts -> ts
          | None -> 0.)
      | None -> 0.
    in
    let entries =
      List.filter_map
        (fun (k, v) ->
           if not (is_textual_key k) then None
           else
             let companion =
               match List.assoc_opt (lru_key_of k) rows with
               | Some cv ->
                   String.length (lru_key_of k)
                   + String.length cv
               | None -> 0
             in
             Some
               ( k,
                 String.length k + String.length v + companion,
                 lru_of k ))
        rows
    in
    let orphans =
      List.filter_map
        (fun (k, _) ->
           if
             is_lru_key k
             && is_textual_key
                  (String.sub k 0 (String.length k - 4))
             && not
                  (List.mem_assoc
                     (String.sub k 0 (String.length k - 4))
                     rows)
           then Some k
           else None)
        rows
    in
    (entries, orphans)

  let evict store ~max_bytes ~max_entries ~keep =
    let entries, orphans = textual_entries store in
    let total =
      List.fold_left (fun a (_, size, _) -> a + size) 0 entries
    in
    let count = List.length entries in
    let over total count =
      (max_bytes > 0 && total > max_bytes)
      || (max_entries > 0 && count > max_entries)
    in
    if not (over total count) then begin
      if orphans <> [] then S.delete_meta store orphans;
      (0, 0)
    end
    else
      let coldest_first =
        List.sort
          (fun (ka, _, ta) (kb, _, tb) ->
             match compare ta tb with
             | 0 -> String.compare ka kb
             | c -> c)
          entries
      in
      let rec go total count victims freed = function
        | [] -> (victims, freed)
        | (k, size, _) :: rest ->
            if not (over total count) then (victims, freed)
            else if Some k = keep then
              go total count victims freed rest
            else
              go (total - size) (count - 1) (k :: victims)
                (freed + size) rest
      in
      let victims, freed = go total count [] 0 coldest_first in
      if victims <> [] || orphans <> [] then
        S.delete_meta store
          (orphans
           @ List.concat_map
               (fun k -> [ k; lru_key_of k ])
               victims);
      (List.length victims, freed)

  (* Throttled sweep, best-effort like the file layer: a
     failed sweep only leaves the store larger.  Runs when
     the import path has the store open (whole-SA warm hits
     never open it and never pay); [keep] is the current
     root's entry key. *)
  let maybe_evict store ~dir ~keep =
    try
      if evict_due ~dir ~marker_name:".defcache.evict-duck"
      then begin
        let max_bytes, max_entries = evict_limits_of_env () in
        ignore (evict store ~max_bytes ~max_entries ~keep)
      end
    with _ -> ()

  (* Layer 2b step 73: unified cross-layer budget.  One
     cap pair over file entries ([*.prev] / [*.graphprev] /
     [whole_sa/*.sa], step 71) plus textual entries (step
     72) combined -- previously each layer spent the full
     cap, so the cache could reach ~2x MAX_MB.  Victims
     are globally coldest across layers (stale tmp first,
     then recency: file mtime vs textual LRU stamp, legacy
     unstamped textual at time 0), so a hot textual entry
     survives a cold whole-SA file and vice versa.
     [keep_files] / [keep_key] (the root being compiled:
     its whole-SA target, graph manifest and textual
     entry) are never evicted, so a single entry larger
     than the cap survives its own mint and is retired by
     a later sweep.  Returns (evicted, bytes_freed) over
     both layers; orphan companions are cleaned whenever
     the sweep runs.  Best-effort like both parents: a
     failed remove/delete only leaves the cache larger. *)
  let evict_unified store ~dir ~max_bytes ~max_entries
      ~keep_files ~keep_key =
    let entries, orphans = textual_entries store in
    let files = cache_entry_files ~dir in
    let total =
      List.fold_left (fun a f -> a + f.cef_size) 0 files
      + List.fold_left (fun a (_, size, _) -> a + size) 0 entries
    in
    let count = List.length files + List.length entries in
    let over total count =
      (max_bytes > 0 && total > max_bytes)
      || (max_entries > 0 && count > max_entries)
    in
    if not (over total count) then begin
      if orphans <> [] then S.delete_meta store orphans;
      (0, 0)
    end
    else
      let victims =
        List.map
          (fun f -> (`File f, f.cef_size, f.cef_mtime, f.cef_tmp))
          files
        @ List.map
            (fun (k, size, ts) -> (`Textual k, size, ts, false))
            entries
        |> List.sort
             (fun (ka, _, ta, tmpa) (kb, _, tb, tmpb) ->
                match (tmpa, tmpb) with
                | true, false -> -1
                | false, true -> 1
                | _ -> (
                    match compare ta tb with
                    | 0 ->
                        String.compare
                          (match ka with
                           | `File f -> f.cef_path
                           | `Textual k -> k)
                          (match kb with
                           | `File f -> f.cef_path
                           | `Textual k -> k)
                    | c -> c))
      in
      let rec go total count evicted freed textual_victims =
        function
        | [] -> (evicted, freed, textual_victims)
        | (victim, size, _, _) :: rest ->
            if not (over total count) then
              (evicted, freed, textual_victims)
            else
              match victim with
              | `File f when List.mem f.cef_path keep_files ->
                  go total count evicted freed textual_victims
                    rest
              | `Textual k when Some k = keep_key ->
                  go total count evicted freed textual_victims
                    rest
              | `File f -> (
                  match
                    (try Sys.remove f.cef_path; true
                     with _ -> false)
                  with
                  | true ->
                      go (total - size) (count - 1)
                        (evicted + 1) (freed + size)
                        textual_victims rest
                  | false ->
                      go total count evicted freed
                        textual_victims rest)
              | `Textual k ->
                  go (total - size) (count - 1) (evicted + 1)
                    (freed + size) (k :: textual_victims) rest
      in
      let evicted, freed, textual_victims =
        go total count 0 0 [] victims
      in
      if textual_victims <> [] || orphans <> [] then
        S.delete_meta store
          (orphans
           @ List.concat_map
               (fun k -> [ k; lru_key_of k ])
               textual_victims);
      (evicted, freed)

  (* Throttled unified sweep; [marker_name] keeps the two
     step-71/72 trigger slots (store-open and post-mint)
     from consuming each other, both now enforcing the
     one combined budget. *)
  let maybe_evict_unified store ~dir ~marker_name ~keep_files
      ~keep_key =
    try
      if evict_due ~dir ~marker_name then begin
        let max_bytes, max_entries = evict_limits_of_env () in
        ignore
          (evict_unified store ~dir ~max_bytes ~max_entries
             ~keep_files ~keep_key)
      end
    with _ -> ()
end

(* Layer 2b step 33: the assemble wiring-point decision, as a
   pure function, before any assemble call site is touched.
   Given whatever [Textual_entry_store.load] returned (already
   [None] on absent/corrupt persisted bytes) and the presented
   root+deps, the decision is either [Use_textual source] --
   only when [textual_entry_reusable] re-proves fingerprint,
   audit-candidate and source equality on this exact graph --
   or [Fallback_whole reason], meaning assemble must run the
   ordinary whole-program path unchanged.  There is no partial
   reuse state: a stale, forged or corrupt entry can only ever
   cost the lookup, never change the compiled output.  Wiring
   this into assemble is the next step; this step pins the
   decision and proves it against the real Duck_store backend
   across close/reopen, not only File_store. *)
type textual_fallback_reason =
  | No_persisted_entry
  | Entry_not_reusable

type textual_decision =
  | Use_textual of string
  | Fallback_whole of textual_fallback_reason

let textual_entry_decision loaded ~root ~deps =
  match loaded with
  | None -> Fallback_whole No_persisted_entry
  | Some entry ->
      if textual_entry_reusable entry ~root ~deps then
        Use_textual entry.entry_source
      else Fallback_whole Entry_not_reusable

(* Layer 2b step 34: wire the step-33 decision into an
   assemble entry point.  [compile_textual_or_whole] is the
   only route a persisted textual entry may take into a
   compile: [Use_textual] compiles the re-proved entry source
   and [whole] is not called; any fallback reason runs
   [whole] unchanged and [compile_textual] is not called.
   A textual compile that raises also falls back to [whole]
   (reported as [Textual_compile_failed]): the entry was
   minted byte-equal for this graph, so a raise means the
   compiler state moved, and the whole path -- never a
   partial or guessed output -- is the answer.  If [whole]
   itself raises, that propagates: it is the real compile.
   The frontend import path does not call this yet (gathering
   the transitive dep texts from disk is the next step), so
   default behaviour is unchanged. *)
type textual_assemble_outcome =
  | Assembled_textual
  | Assembled_whole of textual_fallback_reason
  | Assembled_whole_after_textual_failure

let compile_textual_or_whole loaded ~root ~deps ~compile_textual
    ~whole : string * textual_assemble_outcome =
  match textual_entry_decision loaded ~root ~deps with
  | Fallback_whole reason -> (whole (), Assembled_whole reason)
  | Use_textual source -> (
      try (compile_textual source, Assembled_textual)
      with _ -> (whole (), Assembled_whole_after_textual_failure))

(* Layer 2b step 35: gather the dep texts the frontend import
   path would present to the step-33/34 decision, from disk.
   Resolution mirrors [Sla_import.resolve] exactly (absolute
   path as-is; relative path against [dir] then each ancestor,
   first existing non-directory candidate) and dedup identity
   mirrors its lexical [canonical], because a gather that
   resolved differently from the expander would fingerprint a
   different graph than the one compiled.  Deps come back
   keyed by the literal import path, in source order, which
   is the keying the step-29 audit expects.  Every doubt is
   [None] (whole fallback, where the expander raises its own
   loud FileNotFound): a non-[.sla] import, a duplicated
   literal path, two literals resolving to one canonical file
   (the expander merges it once; concatenation would not), a
   missing file, or any read error.  A dep carrying its own
   [@import] is gathered as-is; the audit refuses it as
   [Nested_import], so transitive gathering stays out until
   the audit admits that shape.  Nothing calls this yet: the
   frontend still routes imports to [whole] until a later
   step wires gather + decision + mint behind SLA_DEFCACHE. *)
let gather_import_deps ~dir ~root =
  let file_exists p =
    try Sys.file_exists p && not (Sys.is_directory p) with _ -> false
  in
  let resolve path =
    if not (Filename.is_relative path) then
      if file_exists path then Some path else None
    else
      let rec go d =
        let cand = Filename.concat d path in
        if file_exists cand then Some cand
        else
          let parent = Filename.dirname d in
          if parent = d then None else go parent
      in
      go dir
  in
  let canonical path =
    let abs =
      if Filename.is_relative path then
        Filename.concat (Sys.getcwd ()) path
      else path
    in
    let parts =
      List.fold_left
        (fun acc part ->
           match part with
           | "" | "." -> acc
           | ".." -> (match acc with _ :: tl -> tl | [] -> [])
           | p -> p :: acc)
        [] (String.split_on_char '/' abs)
    in
    "/" ^ String.concat "/" (List.rev parts)
  in
  let read_file path =
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    s
  in
  match import_eligibility root with
  | No_import -> Some []
  | Refused_imports _ -> None
  | Sla_only -> (
      let paths = import_paths root in
      let rec go seen_literals seen_canonical acc = function
        | [] -> Some (List.rev acc)
        | path :: rest ->
            if List.mem path seen_literals then None
            else
              match resolve path with
              | None -> None
              | Some file ->
                  let key = canonical file in
                  if List.mem key seen_canonical then None
                  else
                    match
                      (try Some (read_file file) with _ -> None)
                    with
                    | None -> None
                    | Some content ->
                        go (path :: seen_literals)
                          (key :: seen_canonical)
                          ((path, content) :: acc) rest
      in
      go [] [] [] paths)

module Duck_textual_entry_store = Textual_entry_store (Duck_store)

(* Layer 2b step 36: wire gather + decision + mint into one
   import-path entry the frontend can sit behind SLA_DEFCACHE
   (default on; explicitly disabled, [whole] runs untouched
   and no cache directory is created, read or written).
   Enabled, the dep texts are
   gathered from disk (step 35; any doubt is
   [Import_gather_refused] and [whole] runs, where the
   expander raises its own loud error), the persisted entry
   for this root key is loaded from the Duck_store in
   [cache_dir] and re-proved by the step-33/34 decision
   before any textual compile.  A whole fallback then tries
   to mint: [textual_cache_entry] re-probes byte equality of
   the textual compile against the [whole] output just
   produced, and only a fresh [Probe_byte_equal] is persisted
   (keyed by root); a diff/refusal/error mints nothing, so
   the next compile takes [whole] again.  Minting costs one
   extra textual compile on the first run of a graph; a
   textual hit skips [whole] (the expander) entirely.
   Store-open failure is [Import_store_unavailable] and
   [whole] still runs; load/mint/save failures are swallowed
   the same way (the output is already correct, the next run
   just falls back).  If [whole] raises, nothing is minted
   and the raise propagates: it is the real compile. *)
type import_assemble_outcome =
  | Import_disabled
  | Import_gather_refused
  | Import_store_unavailable
  | Import_assembled of
      textual_assemble_outcome * compile_outcome option * bool
  | Import_whole_sa_hit
  | Import_whole_sa_minted of bool
  | Import_whole_sa_spliced of bool
(* step 73: a dep edit spliced into the previous whole SA
   without running [whole]; the bool is whether the spliced
   output was persisted under the new fingerprint. *)

let import_outcome_name = function
  | Import_disabled -> "disabled"
  | Import_gather_refused -> "gather_refused"
  | Import_store_unavailable -> "store_unavailable"
  | Import_assembled _ -> "assembled"
  | Import_whole_sa_hit -> "whole_sa_hit"
  | Import_whole_sa_minted _ -> "whole_sa_minted"
  | Import_whole_sa_spliced _ -> "whole_sa_spliced"
(* second component (layer 2b step 37): on a textual hit, how
   the prev-pair splice cache served the entry source
   ([Cached_no_change] = compile_textual not called at all,
   [Spliced] = one changed definition re-lowered, any
   [Whole_fallback _] = full textual compile); [None] when
   no textual hit happened.  Third: an entry was
   minted+persisted this run. *)


(* Layer 2b step 70: whole-SA mint for audit-refused graphs.
   Real crates import deps that themselves @import (nested),
   collide names, etc., so textual audit always refuses and
   nothing ever mints (+75% audit overhead, no hit).  For
   refused graphs only, cache the whole SA keyed by the
   transitive import closure fingerprint (root + every
   transitive .sla dep path/content) + envtag.  Hit returns
   stored SA without compiling; miss runs whole once and
   mints.  Any doubt (non-.sla, missing, unreadable) falls
   back to the old textual/whole path. *)

(* Line-anchored @import scan: real files write one import
   per line without semicolons; split_definitions on every
   transitive dep dominated warm-hit cost.  Only used for
   fingerprint gathering; a missed exotic form makes the
   fingerprint incomplete, so also require every @import
   occurrence count to match the line-anchored count. *)
let import_paths_fast src =
  let paths = ref [] in
  let count_all = ref 0 in
  let n = String.length src in
  let rec scan i =
    if i + 7 <= n then
      if String.sub src i 7 = "@import" then begin
        incr count_all; scan (i + 7)
      end else scan (i + 1)
  in
  scan 0;
  List.iter
    (fun line ->
       let t = String.trim line in
       if String.length t > 8 && String.sub t 0 7 = "@import" then
         match String.index_opt t '"' with
         | Some a -> (
             match String.index_from_opt t (a + 1) '"' with
             | Some b ->
                 paths :=
                   String.sub t (a + 1) (b - a - 1) :: !paths
             | None -> ())
         | None -> ())
    (String.split_on_char '\n' src);
  if List.length !paths = !count_all then List.rev !paths
  else import_paths src

let gather_transitive_deps ~dir ~root =
  let file_exists p =
    try Sys.file_exists p && not (Sys.is_directory p) with _ -> false
  in
  let resolve d path =
    if not (Filename.is_relative path) then
      if file_exists path then Some path else None
    else
      let rec go dd =
        let cand = Filename.concat dd path in
        if file_exists cand then Some cand
        else
          let parent = Filename.dirname dd in
          if parent = dd then None else go parent
      in
      go d
  in
  let read_file path =
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic; s
  in
  (* Layer 2b step 71: modelled surfaces resolve through
     SA_PATH/SA_STD_PATH too (flattener order, incl. the
     [sa_std/] strip), so their content enters the
     fingerprint and an external edit re-mints.  Only a
     surface resolvable nowhere stays literal+envtag. *)
  let env_dirs name =
    match Sys.getenv_opt name with
    | None -> []
    | Some v ->
        List.filter (fun s -> s <> "")
          (String.split_on_char ':' v)
  in
  let resolve_modelled d path =
    match resolve d path with
    | Some _ as hit -> hit
    | None ->
        if not (Filename.is_relative path) then None
        else
          let stripped =
            if
              String.length path > 7
              && String.sub path 0 7 = "sa_std/"
            then
              Some
                (String.sub path 7 (String.length path - 7))
            else None
          in
          let candidates =
            List.concat_map
              (fun base ->
                Filename.concat base path
                ::
                (match stripped with
                 | Some r ->
                     [ Filename.concat base r;
                       Filename.concat
                         (Filename.concat base "sa_std") r ]
                 | None -> []))
              (env_dirs "SA_PATH" @ env_dirs "SA_STD_PATH")
          in
          List.find_opt file_exists candidates
  in
  let seen = Hashtbl.create 64 in
  let seen_modelled = Hashtbl.create 64 in
  let acc = ref [] in
  let rec visit d src =
    List.fold_left
      (fun ok path ->
         if not ok then false
         else if not (Filename.check_suffix path ".sla") then begin
           (* modelled .sai/.sa surface: content when
              resolvable (relative walk, then SA_PATH /
              SA_STD_PATH), else literal + envtag;
              deduplicated per canonical file / literal *)
           (match resolve_modelled d path with
            | Some file ->
                let canon = canonical_key file in
                if not (Hashtbl.mem seen_modelled canon) then begin
                  Hashtbl.add seen_modelled canon ();
                  match
                    (try Some (read_file file) with _ -> None)
                  with
                  | Some content ->
                      acc := (canon, content) :: !acc
                  | None ->
                      acc := (path, "<modelled>") :: !acc
                end
            | None ->
                if not (Hashtbl.mem seen_modelled path) then begin
                  Hashtbl.add seen_modelled path ();
                  acc := (path, "<modelled>") :: !acc
                end);
           true
         end
         else
           match resolve d path with
           | None -> false
           | Some file ->
               let canon = canonical_key file in
               if Hashtbl.mem seen canon then true
               else begin
                 Hashtbl.add seen canon ();
                 match (try Some (read_file file) with _ -> None) with
                 | None -> false
                 | Some content ->
                     acc := (canon, content) :: !acc;
                     visit (Filename.dirname file) content
               end)
      true (import_paths_fast src)
  in
  if visit dir root then Some !acc else None

(* Step 71 naming: [<rootdigest>_<fulldigest>.sa] groups
   one root's versions for per-root retention; the full
   digest still covers key + closure fingerprint + envtag,
   so a hit is exactly as strong as step 70's.  Step-70
   unprefixed files simply miss once, re-mint under the
   new name, and age out under the global cap. *)
let whole_sa_file ~cache_dir ~key ~fingerprint =
  Filename.concat
    (Filename.concat cache_dir "whole_sa")
    (hash_of (canonical_key key)
     ^ "_"
     ^ Digest.to_hex
         (Digest.string
            (canonical_key key ^ "\n" ^ fingerprint ^ "\n"
             ^ envtag_sla ()))
     ^ ".sa")

(* Layer 2b step 73: dep-edit incremental splice for
   whole-SA (audit-refused) graphs.  Until now any dep
   edit changed the closure fingerprint and re-ran [whole]
   once -- the coarsest granularity left.  The largest
   subset provable with the machinery already trusted on
   the single-file path: exactly one file of the graph
   (root or one [.sla] dep; modelled surfaces byte-identical,
   path set unchanged) differs from the persisted graph
   manifest, inside it exactly one plain [fn] definition
   differs, its header (name/params/return, whitespace
   aside) is identical -- a body-only edit -- and the
   section carries no [struct]/[enum] and exactly its own
   [fn] (so the graph type surface is unchanged).  Then:
   the current program is the caller's real expansion
   ([expand_prog], [Sla_import.expand_source] in the
   frontend -- no textual-expansion equivalence is
   claimed), the previous program is that same program
   with the changed decl swapped back to the manifest's
   previous section parsed under the previous graph's
   exact union type surface (tokenized from the manifest;
   duplicate surface names refuse, since seed order would
   matter), and the splice must pass the strict
   step-25/26 allocation proof on both programs plus every
   [splice_source_changed_pp] audit against the previous
   whole SA (located by the manifest graph's fingerprint
   name, so it is the whole lowering of exactly that
   graph).  Allocation-changing edits, signature edits,
   generic siblings, duplicate names, multi-file edits,
   const/struct/macro/impl edits: all refuse and [whole]
   re-mints as before.  Spans of the swapped-back decl are
   section-local; lowering does not embed spans (step 61),
   and generic siblings -- the span-keyed mono case --
   refuse in the skeleton.  The manifest is the previous
   root + transitive dep contents, strict-format and
   digest/envtag-checked like the prev pair, one per root,
   refreshed on every whole-SA mint/splice and evictable
   with the file layer (a missing manifest is an ordinary
   whole re-mint). *)
(* Step 74: the graph type surface, persisted in manifest
   format 2 so a splice need not re-tokenize every file of
   the graph to rebuild it ([graph_surface] was a full
   tokenize of root + deps on the splice path).  Stored
   lazily: a whole-SA mint persists [Surface_unknown]
   (minting must not pay a graph tokenize for a splice
   that may never come; format 1 manifests load as
   unknown too), the first splice computes the surface
   and its refreshed manifest stores [Surface s], later
   splices reuse it.  A body-only single-fn edit cannot
   change the surface (the changed section carries no
   struct/enum and its header is identical, every other
   file is byte-equal), so a spliced refresh re-persists
   the loaded surface without recomputing it.  The stored
   surface is digest-covered with the rest of the body. *)
type stored_surface =
  | Surface_unknown
  | Surface of Sla_parser.type_surface

type graph_manifest = {
  gm_root : string;
  gm_deps : (string * string) list;
  gm_surface : stored_surface;
}

let graph_manifest_path ~cache_dir ~key =
  Filename.concat cache_dir
    (hash_of (canonical_key key) ^ ".graphprev")

let surface_encode (surface : stored_surface) =
  let buf = Buffer.create 256 in
  let str s =
    Printf.bprintf buf "%d\n" (String.length s);
    Buffer.add_string buf s
  in
  let strs xs =
    Printf.bprintf buf "%d\n" (List.length xs);
    List.iter str xs
  in
  (match surface with
   | Surface_unknown -> Buffer.add_string buf "2\n"
   | Surface (structs, enums, generics, variants) ->
       Buffer.add_string buf "1\n";
       strs structs;
       strs enums;
       strs generics;
       Printf.bprintf buf "%d\n" (List.length variants);
       List.iter
         (fun (e, v, kind) ->
            str e;
            str v;
            Buffer.add_string buf
              (match kind with
               | `Struct -> "s\n"
               | `Tuple -> "t\n"
               | `Unit -> "u\n"))
         variants);
  Buffer.contents buf

let surface_decode (blob : string) : stored_surface option =
  let n = String.length blob in
  let pos = ref 0 in
  let line () =
    match String.index_from_opt blob !pos '\n' with
    | Some nl ->
        let s = String.sub blob !pos (nl - !pos) in
        pos := nl + 1;
        Some s
    | None -> None
  in
  let nat () =
    match line () with
    | Some s -> (
        match int_of_string_opt s with
        | Some k when k >= 0 -> Some k
        | _ -> None)
    | None -> None
  in
  let str () =
    match nat () with
    | Some len when !pos + len <= n ->
        let s = String.sub blob !pos len in
        pos := !pos + len;
        Some s
    | _ -> None
  in
  let rec strs k acc =
    if k = 0 then Some (List.rev acc)
    else
      match str () with
      | Some s -> strs (k - 1) (s :: acc)
      | None -> None
  in
  let str_list () =
    match nat () with Some k -> strs k [] | None -> None
  in
  let rec variants k acc =
    if k = 0 then Some (List.rev acc)
    else
      match (str (), str (), line ()) with
      | Some e, Some v, Some "s" ->
          variants (k - 1) ((e, v, `Struct) :: acc)
      | Some e, Some v, Some "t" ->
          variants (k - 1) ((e, v, `Tuple) :: acc)
      | Some e, Some v, Some "u" ->
          variants (k - 1) ((e, v, `Unit) :: acc)
      | _ -> None
  in
  let result =
    match line () with
    | Some "2" -> Some Surface_unknown
    | Some "1" -> (
        match
          (str_list (), str_list (), str_list (), nat ())
        with
        | Some structs, Some enums, Some generics, Some k -> (
            match variants k [] with
            | Some vs ->
                Some (Surface (structs, enums, generics, vs))
            | None -> None)
        | _ -> None)
    | _ -> None
  in
  match result with
  | Some _ when !pos = n -> result
  | _ -> None

let graph_manifest_encode ~root ~deps ~surface =
  let buf = Buffer.create 4096 in
  let blob = surface_encode surface in
  Printf.bprintf buf "%d\n" (String.length blob);
  Buffer.add_string buf blob;
  let entry path content =
    Printf.bprintf buf "%d %d\n" (String.length path)
      (String.length content);
    Buffer.add_string buf path;
    Buffer.add_string buf content
  in
  entry "" root;
  List.iter (fun (p, c) -> entry p c) deps;
  Buffer.contents buf

let save_graph_manifest ~cache_dir ~key ~root ~deps ~surface =
  ensure_dir_p cache_dir;
  let path = graph_manifest_path ~cache_dir ~key in
  let body = graph_manifest_encode ~root ~deps ~surface in
  let tmp =
    Printf.sprintf "%s.tmp.%d" path (Unix.getpid ())
  in
  let oc = open_out_bin tmp in
  (try
     Printf.fprintf oc "sla-defcache-graphprev 2 %s %s sla=%s\n%d %s\n"
       Sys.ocaml_version (envtag_sla ()) sla_cache_tag
       (String.length body)
       (Digest.to_hex (Digest.string body));
     output_string oc body;
     close_out oc
   with exn ->
     close_out_noerr oc;
     (try Sys.remove tmp with _ -> ());
     raise exn);
  Unix.rename tmp path

let load_graph_manifest ~cache_dir ~key : graph_manifest option =
  let path = graph_manifest_path ~cache_dir ~key in
  if not (Sys.file_exists path) then None
  else
    try
      let ic = open_in_bin path in
      let data =
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic))
      in
      match String.index_opt data '\n' with
      | None -> None
      | Some nl1 -> (
          let header = String.sub data 0 nl1 in
          let want v =
            Printf.sprintf "sla-defcache-graphprev %d %s %s sla=%s" v
              Sys.ocaml_version (envtag_sla ()) sla_cache_tag
          in
          let version =
            if header = want 2 then Some 2
            else if header = want 1 then Some 1
            else None
          in
          if version = None then None
          else
            match String.index_from_opt data (nl1 + 1) '\n' with
            | None -> None
            | Some nl2 -> (
                let meta =
                  String.sub data (nl1 + 1) (nl2 - nl1 - 1)
                in
                match String.split_on_char ' ' meta with
                | [ len_s; digest ] -> (
                    match int_of_string_opt len_s with
                    | Some len
                      when len >= 0
                           && String.length data - (nl2 + 1)
                              = len ->
                        let body =
                          String.sub data (nl2 + 1) len
                        in
                        if
                          Digest.to_hex (Digest.string body)
                          <> digest
                        then None
                        else
                          (* Format 2 prefixes the entries
                             with the stored surface blob;
                             format 1 has none. *)
                          let surface_and_start =
                            match version with
                            | Some 1 -> Some (Surface_unknown, 0)
                            | Some 2 -> (
                                match
                                  String.index_opt body '\n'
                                with
                                | Some nl -> (
                                    match
                                      int_of_string_opt
                                        (String.sub body 0 nl)
                                    with
                                    | Some blen
                                      when blen >= 0
                                           && nl + 1 + blen
                                              <= len -> (
                                        match
                                          surface_decode
                                            (String.sub body
                                               (nl + 1) blen)
                                        with
                                        | Some surface ->
                                            Some
                                              ( surface,
                                                nl + 1 + blen )
                                        | None -> None)
                                    | _ -> None)
                                | None -> None)
                            | _ -> None
                          in
                          (match surface_and_start with
                           | None -> None
                           | Some (gm_surface, start) ->
                          let rec entries i acc =
                            if i = len then Some (List.rev acc)
                            else
                              match
                                String.index_from_opt body i '\n'
                              with
                              | None -> None
                              | Some nl -> (
                                  match
                                    String.split_on_char ' '
                                      (String.sub body i
                                         (nl - i))
                                  with
                                  | [ ps; cs ] -> (
                                      match
                                        ( int_of_string_opt ps,
                                          int_of_string_opt cs )
                                      with
                                      | Some pl, Some cl
                                        when pl >= 0 && cl >= 0
                                             && nl + 1 + pl + cl
                                                <= len ->
                                          entries
                                            (nl + 1 + pl + cl)
                                            ( ( String.sub body
                                                  (nl + 1) pl,
                                                String.sub body
                                                  (nl + 1 + pl)
                                                  cl )
                                              :: acc )
                                      | _ -> None)
                                  | _ -> None)
                          in
                           (match entries start [] with
                            | Some (("", gm_root) :: gm_deps) ->
                                touch_file path;
                                Some
                                  { gm_root;
                                    gm_deps;
                                    gm_surface }
                            | _ -> None))
                    | _ -> None)
                | _ -> None))
    with _ -> None

(* Whitespace-collapsed [fn] header: section text through
   the body opening brace (the first [{] after the
   parameter list closes, strings/comments skipped).
   [None] on any shape this scan cannot delimit. *)
let fn_header_text section =
  let n = String.length section in
  let rec skip i =
    if i >= n then i
    else
      match section.[i] with
      | '"' -> skip (skip_string section i)
      | '/' when i + 1 < n && section.[i + 1] = '/' ->
          let j = ref i in
          while !j < n && section.[!j] <> '\n' do incr j done;
          skip !j
      | _ -> i
  in
  let rec find_paren i =
    let i = skip i in
    if i >= n then None
    else if section.[i] = '(' then Some i
    else if section.[i] = '{' || section.[i] = ';' then None
    else find_paren (i + 1)
  in
  let rec close_paren i depth =
    let i = skip i in
    if i >= n then None
    else
      match section.[i] with
      | '(' -> close_paren (i + 1) (depth + 1)
      | ')' ->
          if depth <= 1 then Some (i + 1)
          else close_paren (i + 1) (depth - 1)
      | _ -> close_paren (i + 1) depth
  in
  let rec find_brace i =
    let i = skip i in
    if i >= n then None
    else if section.[i] = '{' then Some i
    else if section.[i] = ';' then None
    else find_brace (i + 1)
  in
  match find_paren 0 with
  | None -> None
  | Some p -> (
      match close_paren p 0 with
      | None -> None
      | Some after -> (
          match find_brace after with
          | None -> None
          | Some b ->
              let buf = Buffer.create b in
              let pending_space = ref false in
              for i = 0 to b - 1 do
                match section.[i] with
                | ' ' | '\t' | '\n' | '\r' ->
                    pending_space := true
                | c ->
                    if !pending_space && Buffer.length buf > 0
                    then Buffer.add_char buf ' ';
                    pending_space := false;
                    Buffer.add_char buf c
              done;
              Some (Buffer.contents buf)))

(* Exact union type surface of the manifest graph, as
   [Sla_import.expand_source] seeded each file: root plus
   every [.sla] dep (modelled surfaces were never walked).
   Duplicate names refuse: with duplicates, seed order
   (walk order, not reproduced here) could matter. *)
let graph_surface (gm : graph_manifest) :
    Sla_parser.type_surface option =
  try
    let texts =
      gm.gm_root
      :: List.filter_map
           (fun (p, c) ->
              if Filename.check_suffix p ".sla" then Some c
              else None)
           gm.gm_deps
    in
    let structs, enums, generics, variants =
      List.fold_left
        (fun (s1, e1, g1, v1) text ->
           let s2, e2, g2, v2 =
             Sla_parser.scan_type_surface
               (Sla_lexer.tokenize text)
           in
           (s1 @ s2, e1 @ e2, g1 @ g2, v1 @ v2))
        ([], [], [], []) texts
    in
    let dup xs =
      List.length xs
      <> List.length (List.sort_uniq String.compare xs)
    in
    if dup structs || dup enums || dup generics then None
    else if
      List.length variants
      <> List.length
           (List.sort_uniq
              (fun (a, b, _) (c, d, _) ->
                 match String.compare a c with
                 | 0 -> String.compare b d
                 | x -> x)
              variants)
    then None
    else Some (structs, enums, generics, variants)
  with _ -> None

(* Returns the spliced SA plus the graph surface to
   re-persist with the refreshed manifest (step 74: the
   surface is unchanged by a body-only edit, so the
   refresh must not recompute it). *)
let try_dep_splice ~cache_dir ~key ~root ~tdeps ~expand_prog :
    (string * Sla_parser.type_surface option) option =
  let refuse reason =
    (match Sys.getenv_opt "SLA_DEFCACHE_TRACE" with
     | Some ("1" | "true" | "on") ->
         Printf.eprintf "sla-defcache: dep_splice_refused %s %s\n%!"
           reason key
     | _ -> ());
    None
  in
  (* face7: raw dep text with [@target-begin] blocks splices
     both variants; expand_source materializes one.  Refuse
     and let the caller mint whole. *)
  if
    Sla_decl_target.contains_target_blocks root
    || List.exists
         (fun (_, c) -> Sla_decl_target.contains_target_blocks c)
         tdeps
  then refuse "target_conditional"
  else
  try
    match load_graph_manifest ~cache_dir ~key with
    | None -> refuse "no_manifest"
    | Some gm ->
        (* exactly one differing file, same path set *)
        let prev_entries = ("", gm.gm_root) :: gm.gm_deps in
        let cur_entries = ("", root) :: tdeps in
        let prev_paths =
          List.sort String.compare (List.map fst prev_entries)
        in
        let cur_paths =
          List.sort String.compare (List.map fst cur_entries)
        in
        if prev_paths <> cur_paths then refuse "path_set_changed"
        else
          let differing =
            List.filter_map
              (fun (p, prev_c) ->
                 match List.assoc_opt p cur_entries with
                 | Some cur_c when cur_c <> prev_c ->
                     Some (p, prev_c, cur_c)
                 | _ -> None)
              prev_entries
          in
          (match differing with
           | [ (path, prev_src, cur_src) ]
             when path = ""
                  || Filename.check_suffix path ".sla" -> (
               (* one plain fn, body-only *)
               match
                 shape_changed
                   (split_definitions prev_src)
                   (split_definitions cur_src)
               with
               | Some [ (_, pd, cd) ]
                 when pd.kind = Func && cd.kind = Func
                      && pd.name = cd.name
                      && count_struct_enum_fn pd.section
                         = (0, 0, 1)
                      && count_struct_enum_fn cd.section
                         = (0, 0, 1)
                      && fn_header_text pd.section
                         = fn_header_text cd.section
                      && fn_header_text cd.section <> None -> (
                   let name = cd.name in
                   (* previous whole SA by fingerprint name *)
                   let prev_sa_path =
                     whole_sa_file ~cache_dir ~key
                       ~fingerprint:
                         (expanded_fingerprint ~root:gm.gm_root
                            ~deps:gm.gm_deps)
                   in
                   if not (Sys.file_exists prev_sa_path) then
                     refuse "prev_sa_missing"
                   else
                     let prev_out =
                       let ic = open_in_bin prev_sa_path in
                       Fun.protect
                         ~finally:(fun () -> close_in_noerr ic)
                         (fun () ->
                            really_input_string ic
                              (in_channel_length ic))
                     in
                     (* current program: real expansion *)
                     let prog = expand_prog () in
                     let changed_decls =
                       List.filter_map
                         (function
                           | Sla_ast.Func f
                             when f.Sla_ast.fname = name ->
                               Some f
                           | _ -> None)
                         prog.Sla_ast.decls
                     in
                     (match changed_decls with
                      | [ cur_fn ]
                        when cur_fn.Sla_ast.ftparams = []
                             && (not cur_fn.Sla_ast.is_proto)
                             && not cur_fn.Sla_ast.is_extern -> (
                          match
                            (match gm.gm_surface with
                             | Surface s -> Some s
                             | Surface_unknown ->
                                 graph_surface gm)
                          with
                          | None -> refuse "surface_duplicate"
                          | Some seed -> (
                              (* AX seed-complete: counts
                                 (0,0,1) on [pd.section] plus
                                 header equality with the
                                 non-generic current fn prove
                                 its own type surface empty
                                 (generic-header shapes bail
                                 on [ftparams] below either
                                 way); skip the pre-scan. *)
                              match
                                (Sla_parser.parse_source ~seed
                                   ~seed_complete:true
                                   pd.section)
                                  .Sla_ast.decls
                              with
                              | [ Sla_ast.Func prev_fn ]
                                when prev_fn.Sla_ast.fname = name
                                     && prev_fn.Sla_ast.ftparams
                                        = []
                                     && (not
                                           prev_fn.Sla_ast
                                             .is_proto)
                                     && not
                                          prev_fn.Sla_ast
                                            .is_extern ->
                                  let prev_prog =
                                    { Sla_ast.decls =
                                        List.map
                                          (function
                                            | Sla_ast.Func f
                                              when f.Sla_ast.fname
                                                   = name ->
                                                Sla_ast.Func
                                                  prev_fn
                                            | d -> d)
                                          prog.Sla_ast.decls }
                                  in
                                  let unchanged, preparsed =
                                    start_gap_unchanged_prog
                                      ~prev_prog ~prog ~name
                                  in
                                  if not unchanged then
                                    refuse "allocation_proof"
                                  else
                                    let skeleton, fresh_section =
                                      match preparsed with
                                      | Some pp ->
                                          ( (match pp.pp_skeleton with
                                             | Some sk -> sk
                                             | None -> None),
                                            pp.pp_changed_section )
                                      | None -> (None, None)
                                    in
                                    (* Step 74: split the
                                       previous SA once.  When
                                       the order audit already
                                       fails (modelled-graph
                                       shape: externs in the
                                       body stream), the
                                       partition route is
                                       doomed -- its plan audit
                                       scans every section
                                       before refusing -- so go
                                       straight to the graph
                                       splice on the shared
                                       items.  Order-clean
                                       outputs keep the old
                                       route order exactly. *)
                                    let items =
                                      split_sa_output prev_out
                                    in
                                    let graph () =
                                      splice_graph_changed ~items
                                        ~name ~skeleton
                                        ~fresh_section
                                    in
                                    if
                                      audit_sa_order_items items
                                      <> []
                                    then
                                      match graph () with
                                      | Some out ->
                                          Some (out, Some seed)
                                      | None ->
                                          refuse "splice_graph"
                                    else
                                      (match
                                         splice_source_changed_pp
                                           ~preparsed ~prev_out
                                           ~name ~source:cur_src
                                       with
                                       | Ok out ->
                                           Some (out, Some seed)
                                       | Error reason -> (
                                           match graph () with
                                           | Some out ->
                                               Some
                                                 (out, Some seed)
                                           | None ->
                                               refuse
                                                 ("splice_"
                                                  ^ fallback_reason_name
                                                      reason)))
                              | _ -> refuse "prev_section_parse"))
                      | _ -> refuse "changed_decl_shape"))
               | _ -> refuse "not_single_fn_body_edit")
           | _ -> refuse "not_single_file_edit")
  with exn -> refuse ("exception_" ^ Printexc.to_string exn)

let compile_import_or_whole_locked ~expand_prog ~cache_dir
    ~source_dir ~key ~root ~compile_textual ~whole :
    string * import_assemble_outcome =
    let tdeps_opt = gather_transitive_deps ~dir:source_dir ~root in
    let whole_sa =
      match tdeps_opt with
      | Some tdeps ->
          Some
            (whole_sa_file ~cache_dir ~key
               ~fingerprint:
                 (expanded_fingerprint ~root ~deps:tdeps))
      | None -> None
    in
    let manifest_path = graph_manifest_path ~cache_dir ~key in
    let whole_sa_hit =
      match whole_sa with
      | Some path when Sys.file_exists path ->
          (try
             let ic = open_in_bin path in
             let sa =
               really_input_string ic (in_channel_length ic) in
             close_in ic; Some sa
           with _ -> None)
      | _ -> None
    in
    match whole_sa_hit with
    | Some sa ->
        (match whole_sa with
         | Some path -> touch_file path
         | None -> ());
        (* keep the graph manifest as recent as the SA it
           describes, so a later dep edit can still splice *)
        if Sys.file_exists manifest_path then
          touch_file manifest_path;
        (sa, Import_whole_sa_hit)
    | None ->
    match gather_import_deps ~dir:source_dir ~root with
    | None -> (whole (), Import_gather_refused)
    | Some deps -> (
        match
          (try
             ensure_dir_p cache_dir;
             Some (Duck_store.open_store cache_dir)
           with _ -> None)
        with
        | None -> (whole (), Import_store_unavailable)
        | Some store ->
            Fun.protect
              ~finally:(fun () ->
                try Duck_store.close store with _ -> ())
              (fun () ->
                let keep_key =
                  Some
                    (Duck_textual_entry_store.meta_key_for key)
                in
                let keep_files =
                  manifest_path
                  ::
                  (match whole_sa with
                   | Some path -> [ path ]
                   | None -> [])
                in
                (* Step 73: throttled unified sweep while
                   the store is open, whichever branch
                   follows; the current root's textual
                   entry, whole-SA target and graph manifest
                   are kept.  One budget over both layers. *)
                Duck_textual_entry_store.maybe_evict_unified
                  store ~dir:cache_dir
                  ~marker_name:".defcache.evict-duck"
                  ~keep_files ~keep_key;
                (* Persist a whole-SA output (whole-minted
                   or spliced) under the current fingerprint
                   plus the graph manifest describing it,
                   then prune versions and run the post-mint
                   unified sweep. *)
                (* [surface]: [Some s] re-persists a surface
                   the splice already holds (step 74);
                   [None] (mint) stores [Surface_unknown] --
                   the first splice computes and stores it. *)
                let persist_whole_sa ?surface path tdeps out =
                  let minted =
                    try
                      ensure_dir_p (Filename.dirname path);
                      let tmp = path ^ ".tmp" in
                      let oc = open_out_bin tmp in
                      output_string oc out; close_out oc;
                      Sys.rename tmp path; true
                    with _ -> false
                  in
                  if minted then begin
                    (try
                       save_graph_manifest ~cache_dir ~key
                         ~root ~deps:tdeps
                         ~surface:
                           (match surface with
                            | Some s -> Surface s
                            | None -> Surface_unknown)
                     with _ -> ());
                    ignore
                      (prune_whole_sa_versions ~cache_dir
                         ~keep_path:path
                         ~keep_n:(whole_sa_keep_of_env ()));
                    Duck_textual_entry_store
                    .maybe_evict_unified store ~dir:cache_dir
                      ~marker_name:".defcache.evict"
                      ~keep_files:(path :: keep_files)
                      ~keep_key
                  end;
                  minted
                in
                if
                  String.length root
                  + List.fold_left
                      (fun a (_, c) -> a + String.length c)
                      0 deps
                  > 200_000
                  || textual_expansion_audit ~root ~deps
                     <> Textual_candidate
                then
                  (match (whole_sa, tdeps_opt) with
                   | Some path, Some tdeps -> (
                       (* Step 73: body-only single-fn dep
                          edit splices into the previous
                          whole SA; every doubt re-mints
                          whole exactly as step 70 did. *)
                       let spliced =
                         match expand_prog with
                         | Some expand_prog ->
                             try_dep_splice ~cache_dir ~key
                               ~root ~tdeps ~expand_prog
                         | None -> None
                       in
                       match spliced with
                       | Some (out, surface) ->
                           let minted =
                             persist_whole_sa ?surface path
                               tdeps out
                           in
                           (out, Import_whole_sa_spliced minted)
                       | None ->
                           let out = whole () in
                           let minted =
                             persist_whole_sa path tdeps out
                           in
                           (out, Import_whole_sa_minted minted))
                   | _ -> (whole (), Import_gather_refused))
                else
                let loaded =
                  try
                    Duck_textual_entry_store.load_keyed store key
                  with _ -> None
                in
                (* Layer 2b step 37: a textual hit no longer
                   pays a full parse+lower of the concatenated
                   text every run.  The re-proved entry source
                   goes through the same persisted prev-pair
                   splice cache as the no-import path
                   ([compile_cached_or_whole]), keyed by this
                   root plus a [#textual] suffix so the two
                   pairs for one file never collide: an
                   unchanged graph is [Cached_no_change]
                   (compile_textual untouched), a re-minted
                   graph whose expansion differs in one
                   function may [Spliced], and every doubt is
                   a [Whole_fallback _] full textual compile
                   -- never [whole] (the expander), which the
                   step-33 re-proof already discharged.  The
                   mint probe below still uses the raw
                   [compile_textual]: byte equality must be
                   proved against a fresh full textual
                   compile, not a spliced/cached output.  A
                   raise anywhere in the splice route is
                   caught by [compile_textual_or_whole] and
                   falls back to [whole] as before. *)
                let splice_outcome = ref None in
                let compile_textual_spliced source =
                  let out, oc =
                    compile_cached_or_whole ~enabled:true
                      ~dir:cache_dir ~key:(key ^ "#textual")
                      ~source
                      ~whole:(fun () -> compile_textual source)
                  in
                  splice_outcome := Some oc;
                  out
                in
                let out, outcome =
                  compile_textual_or_whole loaded ~root ~deps
                    ~compile_textual:compile_textual_spliced ~whole
                in
                let minted =
                  match outcome with
                  | Assembled_whole _ -> (
                      match
                        textual_cache_entry ~root ~deps
                          ~expanded_sa:out ~compile_textual
                      with
                      | Some entry -> (
                          try
                            Duck_textual_entry_store.save_keyed
                              store key entry;
                            true
                          with _ -> false)
                      | None -> false)
                  | Assembled_textual
                  | Assembled_whole_after_textual_failure ->
                      false
                in
                ( out,
                  Import_assembled
                    (outcome, !splice_outcome, minted) )))

(* Layer 2b step 68: import transaction under the same
   [.defcache.lock]; timeout/unavailable runs [whole] and
   neither reads nor writes any cache (reported as
   [Import_store_unavailable], the existing no-cache outcome).
   The nested prev-pair entry re-enters via the depth guard. *)
let compile_import_or_whole ~expand_prog ~enabled ~cache_dir
    ~source_dir ~key ~root ~compile_textual ~whole :
    string * import_assemble_outcome =
  let result =
    if not enabled then (whole (), Import_disabled)
    else
      match
        with_defcache_lock ~dir:cache_dir
          ~timeout_ms:(lock_timeout_ms_of_env ())
          (fun () ->
            compile_import_or_whole_locked ~expand_prog
              ~cache_dir ~source_dir ~key ~root
              ~compile_textual ~whole)
      with
      | Ok result -> result
      | Error _ -> (whole (), Import_store_unavailable)
  in
  (* Step 73: opt-in outcome trace (plumbing, excluded
     from envtag) so a caller that discards the outcome --
     the frontend -- can still show which route served a
     compile when verifying incremental behaviour. *)
  (match Sys.getenv_opt "SLA_DEFCACHE_TRACE" with
   | Some ("1" | "true" | "on") ->
       Printf.eprintf "sla-defcache: %s %s\n%!"
         (import_outcome_name (snd result)) key
   | _ -> ());
  result
