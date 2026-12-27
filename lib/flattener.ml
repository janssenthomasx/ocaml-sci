(* Flattener: SA text -> flat IR.

   Mirrors sci/src/flattener.zig pipeline (simplified to v0.1 scope):
     1. @import expansion (depth-first, seen-set dedup, .sai/.sal
        sidecars for every .sa file);
     2. forbidden-syntax scan ({ } if else while for a.b.c);
     3. [MACRO] collection, then per-line emission with EXPAND /
        [REP n] / [IF] expansion (hygienic renaming of body-defined
        registers and labels, recursion budget 256);
     4. #def constant dictionary (integer expressions over + - *,
        parentheses, decimal/hex literals; redefinition with a
        different value is DuplicateDef) with token folding;
     5. line classification into the flat instruction stream.

   Known deliberate simplifications vs sci are listed in
   docs/MIGRATION.md (builtin macros PRINT!/FORMAT!/INCLUDE! etc.,
   @target-* conditional blocks, package-layout namespacing). *)

open Syntax
open Sa_types

type line = { text : string; file : string; lineno : int }

type macro = {
  mparams : string list;
  mbody : string list;
  mlen : int;
  (* lazily cached raw LHS names containing [%] (caller-visible
     export templates): recomputing them scanned and stripped
     every body line on every EXPAND *)
  mutable mpct_lhs : string list option;
}

type ctx = {
  seen : (string, bool) Hashtbl.t;
  visiting : (string, bool) Hashtbl.t;
  defs : (string, int64) Hashtbl.t;
  macros : (string, macro) Hashtbl.t;
  consts : (string, const_decl) Hashtbl.t;
  extra_paths : string list;
  mutable sigs_rev : string list;
  sig_tbl : (string, func_sig) Hashtbl.t;
  mutable consts_rev : const_decl list;
  mutable const_count : int;
  (* growable inst buffer: append_inst writes in place, no cons
     cell per instruction and no rev/of_list at the end *)
  mutable inst_buf : instruction array;
  mutable inst_count : int;
  mutable expanded_counter : int;
  mutable pending_upstream : upstream_loc option;
  mutable macro_serial : int;
  mutable sig_counter : int;
  mutable include_stack : string list;
  mutable macro_depth : int;
  mutable expanded_lines : int;
  (* SA_PROFILE macro-density counters: EXPAND sites, summed
     macro body lines, [REP] iterations; with the distinct macro
     count they give the expansion reuse ratio that decides
     whether a macro plan cache is worth building *)
  mutable expand_count : int;
  mutable expand_builtin : int;
  mutable expand_body_lines : int;
  mutable expand_distinct : int;
  mutable expand_distinct_body_lines : int;
  expand_seen : (string, unit) Hashtbl.t;
  mutable rep_iters : int;
  mutable rep_body_lines : int;
  mutable tm_expand_subst : float;
  mutable tm_expand_hygiene : float;
  expand_prof : bool;
  (* canonical path -> content already read this load (or handed
     in from the cache manifest): collect and INCLUDE expansion
     reuse it instead of re-reading the same file *)
  contents : (string, string) Hashtbl.t;
  (* directories whose sidecar snapshot this ctx already
     mtime-validated (see sidecar_exists) *)
  sidecar_validated : (string, unit) Hashtbl.t;
  (* per-load register/label intern (compile perf): slice-hash
     buckets so repeated names share one string, no sub copy on hit *)
  mutable intern_buckets : string list array;
  mutable intern_count : int;
  (* SA_PROFILE classify_fast hit/miss + miss head-word histogram:
     decides which slow-path shapes are worth a fast form next.
     Only updated when expand_prof, zero cost otherwise. *)
  mutable fast_hit : int;
  mutable fast_miss : int;
  fast_miss_shapes : (string, int) Hashtbl.t;
}

let trap_at (t : Trap.t) ~file ~lineno ~msg ?hint ?reg () =
  Trap.raise_report
    (Trap.make t ~message:msg ~file ~line:lineno ~source_line:lineno
       ?register:reg ?hint ())

let read_file_content path =
  let ic =
    try open_in_bin path with
    | Sys_error _ ->
        Trap.raise_report
          (Trap.make Trap.Import_resolution_failed
             ~message:(Printf.sprintf "cannot open '%s'" path)
             ~file:path ~hint:"check the @import path or SA_PATH" ())
  in
  let content =
    try Util.read_channel_capped ic path with
    | Sys_error msg ->
        (try close_in ic with _ -> ());
        Trap.raise_report
          (Trap.make Trap.Import_resolution_failed ~message:msg ~file:path
             ~hint:"split the file or raise SA_MAX_SOURCE_BYTES" ())
  in
  close_in ic;
  content

(* Visit each line of [content] in order, including the final
   segment after a trailing newline (possibly empty), with CRLF
   stripped.  Shared by read_file_lines and collect_file_into so
   collect can push/expand lines during the scan instead of
   building a raw list and traversing it again. *)
let iter_content_lines content f =
  let n = String.length content in
  let start = ref 0 in
  let lineno = ref 1 in
  for i = 0 to n - 1 do
    if content.[i] = '\n' then begin
      let len = i - !start in
      let len =
        if len > 0 && content.[i - 1] = '\r' then len - 1 else len
      in
      f (String.sub content !start len) !lineno;
      incr lineno;
      start := i + 1
    end
  done;
  let len = n - !start in
  let len =
    if len > 0 && content.[n - 1] = '\r' then len - 1 else len
  in
  f (String.sub content !start len) !lineno

let read_file_lines path =
  let content = read_file_content path in
  let acc = ref [] in
  iter_content_lines content
    (fun text lineno -> acc := { text; file = path; lineno } :: !acc);
  List.rev !acc

(* Lexical path normalization: make absolute against cwd and fold
   "." / ".." components without touching the filesystem. *)
let normalize_path path =
  let absolute =
    if Util.starts_with path "/" then path else Filename.concat (Sys.getcwd ()) path
  in
  let parts = Util.split_on_char '/' absolute in
  let stack = ref [] in
  List.iter
    (fun p ->
       match p with
       | "" | "." -> ()
       | ".." ->
           (match !stack with [] -> () | _ :: r -> stack := r)
       | x -> stack := x :: !stack)
    parts;
  "/" ^ String.concat "/" (List.rev !stack)

let dirname path =
  match String.rindex_opt path '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i

let env_list name =
  match Sys.getenv_opt name with
  | None -> []
  | Some v -> Util.filter (fun s -> s <> "") (Util.split_on_char ':' v)

(* Success-only memo for resolve_import: batch builds resolve
   the same imports from the same directories hundreds of
   times, each paying env parsing, base dedup and file_exists
   probes.  Key carries everything resolution depends on
   (importing dir, extra_paths, SA_PATH, SA_STD_PATH, cwd).
   Failures are not cached, so a file created later in the
   same process still resolves; a closer shadowing file
   appearing mid-process is the accepted stale risk, same
   class as the contents table. *)
let resolve_cache : (string, string) Hashtbl.t = Hashtbl.create 256

let resolve_import_uncached ~from_file ~extra_paths path =
  (* Mirrors sci pkg/resolver.zig resolveRelativeImport: try
     base/import_path; on failure strip the first path segment and
     retry (this is what lets [src/helpers/index.sa] resolve from
     [src/index.sa] while bare cross-directory imports fail). *)
  let has_known_ext p =
    Util.ends_with p ".sa" || Util.ends_with p ".sal" ||
    Util.ends_with p ".sai" || Util.ends_with p ".sla"
  in
  let probe_ext cand =
    if has_known_ext cand then cand
    else if Sys.file_exists (cand ^ ".sa") then cand ^ ".sa"
    else if Sys.file_exists (cand ^ ".sal") then cand ^ ".sal"
    else if Sys.file_exists (cand ^ ".sai") then cand ^ ".sai"
    else cand
  in
  let find_with_stripping base initial =
    let rec go cur =
      let cand =
        if Util.starts_with cur "/" then cur else Filename.concat base cur
      in
      let cand = probe_ext cand in
      if Sys.file_exists cand then Some cand
      else
        match String.index_opt cur '/' with
        | Some i -> go (String.sub cur (i + 1) (String.length cur - i - 1))
        | None -> None
    in
    go initial
  in
  (* Lazy first-hit search in exactly the old attempt order
     (compile perf): the eager form probed every base, every
     std base and the sibling readdir scan even when the first
     relative candidate hit, which made each @import line cost
     ~100us on import-dense units.  Duplicate bases are skipped
     (same probe, same answer); env lists are read once. *)
  let sa_path = env_list "SA_PATH" in
  let sa_std = env_list "SA_STD_PATH" in
  let cwd = Sys.getcwd () in
  let dedup xs =
    let seen = Hashtbl.create 8 in
    Util.filter
      (fun x ->
         if Hashtbl.mem seen x then false
         else begin Hashtbl.replace seen x true; true end)
      xs
  in
  let bases = dedup (dirname from_file :: cwd :: (extra_paths @ sa_path @ sa_std)) in
  let std_bases = dedup (cwd :: sa_std @ extra_paths) in
  let stripped =
    if Util.starts_with path "sa_std/" then
      Some (String.sub path 7 (String.length path - 7))
    else None
  in
  let rec first_in f = function
    | [] -> None
    | x :: r -> (match f x with Some _ as hit -> hit | None -> first_in f r)
  in
  let attempt =
    match first_in (fun base -> find_with_stripping base path) bases with
    | Some _ as hit -> hit
    | None ->
        (match
           first_in
             (fun b ->
                match find_with_stripping b path with
                | Some _ as hit -> hit
                | None ->
                    (match stripped with
                     | Some r -> find_with_stripping (Filename.concat b "sa_std") r
                     | None -> None))
             std_bases
         with
         | Some _ as hit -> hit
         | None ->
             (* last resort: one-level sibling search under each
                std root's parent (plugin layout: sa_plugin_deno
                imports the bare "sa_http_client.sai" shipped by
                sa_plugin_http_client) *)
             first_in
               (fun base ->
                  let parent = dirname base in
                  match find_with_stripping parent path with
                  | Some _ as hit -> hit
                  | None ->
                      let names =
                        try Array.to_list (Sys.readdir parent) with _ -> []
                      in
                      first_in
                        (fun name ->
                           let d = Filename.concat parent name in
                           if Sys.is_directory d then find_with_stripping d path
                           else None)
                        names)
               (dedup (sa_std @ extra_paths @ sa_path)))
  in
  match attempt with
  | Some c -> normalize_path c
  | None ->
      Trap.raise_report
        (Trap.make Trap.Import_resolution_failed
           ~message:(Printf.sprintf "cannot resolve import \"%s\"" path)
           ~file:from_file
           ~hint:"searched relative to the importing file (with segment stripping), SA_PATH and sa_std"
           ())

let resolve_import ~from_file ~extra_paths path =
  let key =
    String.concat "\000"
      (dirname from_file :: path :: Sys.getcwd ()
       :: (match Sys.getenv_opt "SA_PATH" with Some v -> v | None -> "")
       :: (match Sys.getenv_opt "SA_STD_PATH" with Some v -> v | None -> "")
       :: extra_paths)
  in
  match Hashtbl.find_opt resolve_cache key with
  | Some hit -> hit
  | None ->
      let resolved = resolve_import_uncached ~from_file ~extra_paths path in
      Hashtbl.replace resolve_cache key resolved;
      resolved

(* First non-whitespace char, or '\000' for a blank line.  Gates the
   per-line strip_comment+trim scans below: ordinary instruction
   lines (the ococ common case) skip them entirely. *)
let first_non_ws text =
  let n = String.length text in
  let i = ref 0 in
  while !i < n
        && (text.[!i] = ' ' || text.[!i] = '\t' || text.[!i] = '\r'
            || text.[!i] = '\n')
  do
    incr i
  done;
  if !i < n then text.[!i] else '\000'

let is_import_line text =
  (* allocation-free form of trim(strip_comment) prefix test:
     a comment cannot precede the @import token on a line that
     starts with it, so the prefix check alone is equivalent.
     Word boundary: a definition named [@imported_foo] is not an
     import line (the referee SLA corpus defines such names). *)
  let n = String.length text in
  let i = ref 0 in
  while !i < n
        && (text.[!i] = ' ' || text.[!i] = '\t' || text.[!i] = '\r'
            || text.[!i] = '\n')
  do
    incr i
  done;
  n - !i >= 7
  && text.[!i] = '@' && text.[!i + 1] = 'i' && text.[!i + 2] = 'm'
  && text.[!i + 3] = 'p' && text.[!i + 4] = 'o' && text.[!i + 5] = 'r'
  && text.[!i + 6] = 't'
  && (n - !i = 7
      || (match text.[!i + 7] with
          | ' ' | '\t' | '"' | '\r' | '\n' -> true
          | _ -> false))

let parse_import_path text ~file ~lineno =
  let t = Util.strip_comment_trim text in
  let rest = String.trim (String.sub t 7 (String.length t - 7)) in
  if rest = "" || rest.[0] <> '"' then
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:"@import requires a quoted path"
      ~hint:"@import \"path/file.sa\"" ();
  let endq =
    let rec go i esc =
      if i >= String.length rest then None
      else if esc then go (i + 1) false
      else if rest.[i] = '\\' then go (i + 1) true
      else if rest.[i] = '"' && i > 0 then Some i
      else go (i + 1) false
    in
    go 1 false
  in
  match endq with
  | None ->
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:"unterminated @import path" ();
  | Some i ->
      let trailing = String.trim (String.sub rest (i + 1) (String.length rest - i - 1)) in
      if trailing <> "" && not (Util.starts_with trailing "//") then
        trap_at Trap.Forbidden_syntax ~file ~lineno
          ~msg:"unexpected text after @import path" ();
      String.sub rest 1 (i - 1)

(* Sidecar existence via directory snapshot (compile perf):
   every .sa file pays two Sys.file_exists probes (.sai/.sal),
   and batch units re-probe the same directories hundreds of
   times.  Hybrid threshold: the first probes in a directory
   go direct (a one-off file in a huge directory must not pay
   a full readdir), after that the directory is snapshotted
   once into a name set and probes become hash lookups.
   The snapshot carries the directory mtime and is validated
   once per ctx (one stat per directory per unit): a sidecar
   appearing between units changes the directory mtime, the
   snapshot is dropped, and the cache manifest rekeys as its
   contract requires.  Within one collect a just-created
   sidecar may still be missed -- same class as the contents
   table.  A failed readdir disables the snapshot for that
   directory permanently (direct probes). *)
let sidecar_dir_sets :
    (string, ((string, unit) Hashtbl.t * float) option) Hashtbl.t =
  Hashtbl.create 64

let sidecar_probe_counts : (string, int) Hashtbl.t = Hashtbl.create 64

let dir_mtime dir =
  try (Unix.stat dir).Unix.st_mtime with _ -> -1.0

let sidecar_exists ctx sib =
  let dir = dirname sib in
  let snapshot () =
    match Hashtbl.find_opt sidecar_dir_sets dir with
    | Some (Some (names, mtime)) ->
        if Hashtbl.mem ctx.sidecar_validated dir then Some names
        else begin
          Hashtbl.replace ctx.sidecar_validated dir ();
          if dir_mtime dir = mtime then Some names
          else begin
            Hashtbl.remove sidecar_dir_sets dir;
            Hashtbl.remove sidecar_probe_counts dir;
            None
          end
        end
    | _ -> None
  in
  match snapshot () with
  | Some names -> Hashtbl.mem names (Filename.basename sib)
  | None ->
      (match Hashtbl.find_opt sidecar_dir_sets dir with
       | Some None -> Sys.file_exists sib
       | _ ->
           let n =
             match Hashtbl.find_opt sidecar_probe_counts dir with
             | Some n -> n
             | None -> 0
           in
           if n < 32 then begin
             Hashtbl.replace sidecar_probe_counts dir (n + 1);
             Sys.file_exists sib
           end
           else begin
             let mtime = dir_mtime dir in
             let names =
               try
                 let t = Hashtbl.create 256 in
                 Array.iter
                   (fun name -> Hashtbl.replace t name ())
                   (Sys.readdir dir);
                 Some (t, mtime)
               with _ -> None
             in
             Hashtbl.replace sidecar_dir_sets dir names;
             Hashtbl.replace ctx.sidecar_validated dir ();
             match names with
             | Some (t, _) -> Hashtbl.mem t (Filename.basename sib)
             | None -> Sys.file_exists sib
           end)

let stem_of path =
  let n = String.length path in
  if n > 3 && String.sub path (n - 3) 3 = ".sa" then String.sub path 0 (n - 3)
  else path

(* Growable line buffer (compile perf): collect_file used to return
   a fresh list per file and concat_map/append copied the whole
   imported subtree at every level, so a chain of N imports cost
   O(N^2) cons copies (400-file chain, 80k lines: collect 0.80s vs
   0.13s for a flat 366k-line file).  Pushing into one shared array
   in the original traversal order (sidecars first, then raw lines
   with imports expanded in place) keeps seen/visiting semantics,
   diamond-import position, and error order identical. *)
type line_buf = { mutable arr : line array; mutable len : int }

let line_buf_create () =
  { arr = Array.make 1024 { text = ""; file = ""; lineno = 0 }; len = 0 }

let line_buf_push buf ln =
  if buf.len = Array.length buf.arr then begin
    let bigger = Array.make (2 * buf.len) ln in
    Array.blit buf.arr 0 bigger 0 buf.len;
    buf.arr <- bigger
  end;
  buf.arr.(buf.len) <- ln;
  buf.len <- buf.len + 1

let line_buf_to_list buf =
  (* cons from the tail: Array.sub copied the whole buffer first *)
  let acc = ref [] in
  for i = buf.len - 1 downto 0 do
    acc := buf.arr.(i) :: !acc
  done;
  !acc

(* [canon] is already normalized: resolved imports, sidecar
   siblings and INCLUDE targets arrive canonical, and re-running
   normalize_path (split/fold/concat) per import was pure waste.
   [orig] keeps the caller's spelling for the cycle diagnostic and
   the .sa sidecar gate. *)
let rec collect_file_into_canon ctx buf ~sidecar ~orig canon =
  if Hashtbl.mem ctx.seen canon then ()
  else if Hashtbl.mem ctx.visiting canon then
    Trap.raise_report
      (Trap.make Trap.Forbidden_syntax
         ~message:(Printf.sprintf "import cycle involving '%s'" orig)
         ~file:orig ~hint:"remove the cyclic @import" ())
  else begin
    Hashtbl.replace ctx.visiting canon true;
    if not sidecar && Util.ends_with orig ".sa" then
      List.iter
        (fun ext ->
           let sib = stem_of canon ^ ext in
           if sidecar_exists ctx sib then
             collect_file_into_canon ctx buf ~sidecar:true ~orig:sib sib)
        [ ".sai"; ".sal" ];
    (* fused scan: lines are pushed / imports expanded during the
       content scan, no raw list is built and re-traversed *)
    let content =
      match Hashtbl.find_opt ctx.contents canon with
      | Some c -> c
      | None ->
          let c = read_file_content canon in
          Hashtbl.replace ctx.contents canon c;
          c
    in
    iter_content_lines content
      (fun text lineno ->
         if is_import_line text then begin
           let p = parse_import_path text ~file:canon ~lineno in
           let resolved =
             resolve_import ~from_file:canon ~extra_paths:ctx.extra_paths p
           in
           collect_file_into_canon ctx buf ~sidecar:false ~orig:resolved
             resolved
         end
         else line_buf_push buf { text; file = canon; lineno });
    Hashtbl.remove ctx.visiting canon;
    Hashtbl.replace ctx.seen canon true
  end

let collect_file_into ctx buf ~sidecar path =
  collect_file_into_canon ctx buf ~sidecar ~orig:path (normalize_path path)

let collect_file ctx ~sidecar path =
  let buf = line_buf_create () in
  collect_file_into ctx buf ~sidecar path;
  line_buf_to_list buf

let collect_file_canon ctx ~sidecar canon =
  let buf = line_buf_create () in
  collect_file_into_canon ctx buf ~sidecar ~orig:canon canon;
  line_buf_to_list buf

(* ---------------- forbidden syntax ---------------- *)

let is_ident_char c = Util.is_ident_char c

let find_word_masked masked word =
  let wl = String.length word and n = String.length masked in
  let rec go i =
    if i + wl > n then None
    else if String.sub masked i wl = word then begin
      let before_ok = i = 0 || not (is_ident_char masked.[i - 1]) in
      let after = i + wl in
      let after_ok = after >= n || not (is_ident_char masked.[after]) in
      if before_ok && after_ok then Some i else go (i + 1)
    end
    else go (i + 1)
  in
  go 0

let find_property_chain masked =
  let n = String.length masked in
  let ident_end i =
    let j = ref i in
    while !j < n && is_ident_char masked.[!j] do incr j done;
    !j
  in
  let rec go i =
    if i >= n then None
    else if Util.is_ident_start masked.[i] then begin
      let j = ident_end i in
      if j < n && masked.[j] = '.' && j + 1 < n && Util.is_ident_start masked.[j + 1] then begin
        let k = ident_end (j + 1) in
        if k < n && masked.[k] = '.' && k + 1 < n && Util.is_ident_start masked.[k + 1] then
          Some i
        else go (i + 1)
      end
      else go (i + 1)
    end
    else go (i + 1)
  in
  go 0

(* ident char/start tables for the per-line forbidden scan: one
   unsafe table probe instead of two nested predicate calls per
   character (compile perf) *)
let ident_start_tbl =
  String.init 256 (fun i ->
      let c = Char.chr i in
      if Util.is_ident_start c then '\001' else '\000')

let ident_char_tbl =
  String.init 256 (fun i ->
      let c = Char.chr i in
      if Util.is_ident_char c then '\001' else '\000')

let[@inline] is_ident_start_fast c =
  String.unsafe_get ident_start_tbl (Char.code c) = '\001'

let rec ident_end_from raw n j =
  if j < n
     && String.unsafe_get ident_char_tbl (Char.code raw.[j]) = '\001'
  then ident_end_from raw n (j + 1)
  else j

let forbidden_bad line tok =
  trap_at Trap.Forbidden_syntax ~file:line.file ~lineno:line.lineno
    ~msg:(Printf.sprintf "forbidden syntax '%s' in SA text" tok)
    ~hint:"SA is flat: use labels + jmp/br and #def offsets, no blocks or keywords" ()

let forbidden_token line =
  (* pure verdict form of check_forbidden: the root prescan
     fusion records the first candidate without trapping, since
     @target filtering may still remove the line (compile perf).
     single allocation-free pass: strings and //
     comments are skipped like the old masked scan; error order
     preserved: brace, then keyword, then property chain.  A brace
     traps on sight (it outranks everything, so the rest of the
     line cannot change the verdict); once a keyword is found the
     remaining idents only need skipping while still watching for
     a brace outside strings/comments. *)
  let raw = line.text in
  let n = String.length raw in
  let i0 = ref 0 in
  while !i0 < n && (raw.[!i0] = ' ' || raw.[!i0] = '\t') do incr i0 done;
  let skip =
    !i0 >= n || raw.[!i0] = '$'
    || (!i0 + 6 <= n
        && raw.[!i0] = '@' && raw.[!i0 + 1] = 'c' && raw.[!i0 + 2] = 'o'
        && raw.[!i0 + 3] = 'n' && raw.[!i0 + 4] = 's'
        && raw.[!i0 + 5] = 't')
  in
  if skip then None
  else begin
    let kw = ref None and chain = ref false and bad = ref None in
    let i = ref 0 in
    while !i < n do
      let c = raw.[!i] in
      if c = '"' then begin
        incr i;
        let esc = ref false in
        while !i < n && (!esc || raw.[!i] <> '"') do
          esc := (not !esc) && raw.[!i] = '\\';
          incr i
        done;
        if !i < n then incr i
      end
      else if c = '/' && !i + 1 < n && raw.[!i + 1] = '/' then
        i := n
      else if c = '{' || c = '}' then begin
        bad := Some (String.make 1 c);
        i := n
      end
      else if is_ident_start_fast c then begin
        let a = !i in
        let j = ident_end_from raw n a in
        if !kw = None then begin
          (* length + literal char dispatch, no word_eq closure *)
          (match j - a with
           | 2 ->
               if raw.[a] = 'i' && raw.[a + 1] = 'f' then kw := Some "if"
           | 3 ->
               if raw.[a] = 'f' && raw.[a + 1] = 'o' && raw.[a + 2] = 'r'
               then kw := Some "for"
           | 4 ->
               if raw.[a] = 'e' && raw.[a + 1] = 'l' && raw.[a + 2] = 's'
                  && raw.[a + 3] = 'e'
               then kw := Some "else"
           | 5 ->
               if raw.[a] = 'w' && raw.[a + 1] = 'h' && raw.[a + 2] = 'i'
                  && raw.[a + 3] = 'l' && raw.[a + 4] = 'e'
               then kw := Some "while"
           | _ -> ());
          if not !chain
             && j < n && raw.[j] = '.' && j + 1 < n
             && is_ident_start_fast raw.[j + 1] then begin
            let k = ident_end_from raw n (j + 1) in
            if k < n && raw.[k] = '.' && k + 1 < n
               && is_ident_start_fast raw.[k + 1] then chain := true
          end
        end;
        i := j
      end
      else incr i
    done;
    match !bad with
    | Some _ as b -> b
    | None ->
        (match !kw with
         | Some _ as w -> w
         | None -> if !chain then Some "a.b.c" else None)
  end

let check_forbidden line =
  match forbidden_token line with
  | Some tok -> forbidden_bad line tok
  | None -> ()

(* ---------------- macros ---------------- *)

let starts_word text word =
  (* allocation-free: skip leading whitespace in place instead of
     String.trim on every line (compile perf) *)
  let len = String.length text in
  let i = ref 0 in
  while !i < len && (text.[!i] = ' ' || text.[!i] = '\t'
                     || text.[!i] = '\r' || text.[!i] = '\n') do
    incr i
  done;
  let n = String.length word in
  len - !i >= n
  && (let rec eq j = j >= n || (text.[!i + j] = word.[j] && eq (j + 1)) in
      eq 0)
  && (len - !i = n || text.[!i + n] = ' ' || text.[!i + n] = '\t')

let strip_macro_param tok =
  let tok = String.trim tok in
  let tok =
    if Util.starts_with tok "%" then
      String.sub tok 1 (String.length tok - 1)
    else tok
  in
  (* definitions write params comma-separated: "%a, %b" *)
  let n = ref (String.length tok) in
  while !n > 0 && (tok.[!n - 1] = ',' || tok.[!n - 1] = ' ' || tok.[!n - 1] = '\t') do
    decr n
  done;
  String.sub tok 0 !n

(* [known]: prescan verdict from the caller.  Some false = definitely
   absent, return untouched; Some true = definitely present, skip the
   exists scan; None = unknown (e.g. @target filtering may have
   removed the only occurrence), scan as before. *)
let collect_macros ctx ?known lines =
  if known = Some false then lines
  else if known = None
          && not (List.exists (fun ln -> starts_word ln.text "[MACRO]") lines)
  then lines
  else
  let out = ref [] in
  let i = ref 0 in
  let arr = Array.of_list lines in
  let n = Array.length arr in
  while !i < n do
    let ln = arr.(!i) in
    if starts_word ln.text "[MACRO]" then begin
      let t = String.trim ln.text in
      let rest = String.trim (String.sub t 7 (String.length t - 7)) in
      let rest =
        let b = Buffer.create (String.length rest) in
        String.iter (fun c -> Buffer.add_char b (if c = ',' then ' ' else c)) rest;
        Buffer.contents b
      in
      let toks = Util.split_ws rest in
      (match toks with
       | [] ->
           trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
             ~msg:"[MACRO] requires a name" ();
       | name :: params ->
           let params = Util.map strip_macro_param params in
           let body = ref [] in
           let closed = ref false in
           incr i;
           while !i < n && not !closed do
             let bl = arr.(!i) in
             let bt = String.trim bl.text in
             if bt = "[END_MACRO]" then closed := true
             else if starts_word bt "[MACRO]" then
               trap_at Trap.Forbidden_syntax ~file:bl.file ~lineno:bl.lineno
                 ~msg:"nested [MACRO] definition" ()
             else body := bl.text :: !body;
             incr i
           done;
           if not !closed then
             trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
               ~msg:"unterminated [MACRO] (missing [END_MACRO])" ();
           let new_mac =
             { mparams = params; mbody = List.rev !body;
               mlen = List.length !body; mpct_lhs = None } in
           (match Hashtbl.find_opt ctx.macros name with
            | Some old_mac
              when old_mac.mparams = new_mac.mparams &&
                   old_mac.mbody = new_mac.mbody -> ()
            | Some _ ->
                trap_at Trap.Duplicate_def ~file:ln.file ~lineno:ln.lineno
                  ~msg:(Printf.sprintf "duplicate macro '%s'" name) ()
            | None -> Hashtbl.replace ctx.macros name new_mac))
    end
    else begin
      out := ln :: !out;
      incr i
    end
  done;
  List.rev !out

(* ---------------- #def dictionary ---------------- *)

(* Integer literal with wrapping (mod 2^64) semantics so literals
   like 18446744073709551615 parse to their u64 bit pattern.
   Slice form: classify_fast calls this per immediate operand, so
   no String.sub/trim, no refs, native-int accumulation until the
   value nears max_int, then Int64 continuation in place.  Helpers
   are top-level with explicit args: a capturing local recursion
   allocates a closure per call and loses the win.  Semantics match
   the old token parser exactly, including the quirk that a leading
   underscore (after sign/0x) is rejected even if digits follow. *)
let parse_int_digit hex c =
  if c >= '0' && c <= '9' then Char.code c - Char.code '0'
  else if hex && c >= 'a' && c <= 'f' then 10 + Char.code c - Char.code 'a'
  else if hex && c >= 'A' && c <= 'F' then 10 + Char.code c - Char.code 'A'
  else -1

let rec parse_int_go64 s i n hex acc =
  if i >= n then Some acc
  else begin
    let c = s.[i] in
    if c = '_' then parse_int_go64 s (i + 1) n hex acc
    else begin
      let d = parse_int_digit hex c in
      if d < 0 then None
      else
        parse_int_go64 s (i + 1) n hex
          (Int64.add (Int64.mul acc (if hex then 16L else 10L))
             (Int64.of_int d))
    end
  end

let rec parse_int_go s i n hex limit acc =
  if i >= n then Some (Int64.of_int acc)
  else begin
    let c = s.[i] in
    if c = '_' then parse_int_go s (i + 1) n hex limit acc
    else begin
      let d = parse_int_digit hex c in
      if d < 0 then None
      else if acc > limit then
        parse_int_go64 s i n hex (Int64.of_int acc)
      else
        parse_int_go s (i + 1) n hex limit
          (acc * (if hex then 16 else 10) + d)
    end
  end

(* Exact token in [lo, hi): no surrounding whitespace. *)
let parse_int_slice_exact s lo hi =
  if lo >= hi then None
  else begin
    let (neg, start) =
      if s.[lo] = '-' then (true, lo + 1)
      else if s.[lo] = '+' then (false, lo + 1)
      else (false, lo)
    in
    let hex =
      start + 1 < hi && s.[start] = '0'
      && (s.[start + 1] = 'x' || s.[start + 1] = 'X')
    in
    let i0 = if hex then start + 2 else start in
    if i0 >= hi || parse_int_digit hex s.[i0] < 0 then None
    else begin
      let limit = (max_int - 15) / (if hex then 16 else 10) in
      match parse_int_go s i0 hi hex limit 0 with
      | Some v -> Some (if neg then Int64.neg v else v)
      | None -> None
    end
  end

(* Trim-in-place (String.trim character set), then exact. *)
let parse_int_slice s lo hi =
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' in
  let rec lo' i = if i < hi && is_ws s.[i] then lo' (i + 1) else i in
  let rec hi' i = if i > lo && is_ws s.[i - 1] then hi' (i - 1) else i in
  parse_int_slice_exact s (lo' lo) (hi' hi)

let parse_int_token s = parse_int_slice s 0 (String.length s)

let eval_def_expr ~file ~lineno defs s =
  let n = String.length s in
  let pos = ref 0 in
  let skip_ws () =
    while !pos < n && (s.[!pos] = ' ' || s.[!pos] = '\t') do incr pos done
  in
  let peek () = skip_ws (); if !pos < n then Some s.[!pos] else None in
  let fail msg =
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:(Printf.sprintf "#def evaluation: %s" msg) ()
  in
  let rec parse_expr depth =
    if depth > 32 then fail "expression too deep";
    let acc = ref (parse_term depth) in
    let rec loop () =
      match peek () with
      | Some '+' -> incr pos; acc := Int64.add !acc (parse_term depth); loop ()
      | Some '-' -> incr pos; acc := Int64.sub !acc (parse_term depth); loop ()
      | _ -> ()
    in
    loop ();
    !acc
  and parse_term depth =
    let acc = ref (parse_factor depth) in
    let rec loop () =
      match peek () with
      | Some '*' -> incr pos; acc := Int64.mul !acc (parse_factor depth); loop ()
      | _ -> ()
    in
    loop ();
    !acc
  and parse_factor depth =
    match peek () with
    | Some '-' -> incr pos; Int64.neg (parse_factor (depth + 1))
    | Some '+' -> incr pos; parse_factor (depth + 1)
    | Some '(' ->
        incr pos;
        let v = parse_expr (depth + 1) in
        (match peek () with
         | Some ')' -> incr pos; v
         | _ -> fail "missing ) in #def expression");
    | Some c when Util.is_ident_start c ->
        let start = !pos in
        while !pos < n && Util.is_ident_char s.[!pos] do incr pos done;
        let name = String.sub s start (!pos - start) in
        (match Hashtbl.find_opt defs name with
         | Some v -> v
         | None -> fail (Printf.sprintf "undefined name '%s'" name));
    | Some _ ->
        let start = !pos in
        while !pos < n && (Util.is_ident_char s.[!pos]) do incr pos done;
        let tok = String.sub s start (!pos - start) in
        (match parse_int_token tok with
         | Some v -> v
         | None -> fail (Printf.sprintf "bad literal '%s'" tok));
    | None -> fail "unexpected end of #def expression"
  in
  let v = parse_expr 0 in
  (match peek () with
   | None -> v
   | Some c -> fail (Printf.sprintf "unexpected character '%c'" c))

let register_def ctx ln t =
  let rest = String.trim (String.sub t 4 (String.length t - 4)) in
  match Util.split_once_outside_quotes rest '=' with
  | name, Some expr ->
      let name = String.trim name in
      if not (Util.is_ident name) then
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:(Printf.sprintf "invalid #def name '%s'" name) ();
      let v = eval_def_expr ~file:ln.file ~lineno:ln.lineno ctx.defs (String.trim expr) in
      (match Hashtbl.find_opt ctx.defs name with
       | Some old when old <> v ->
           trap_at Trap.Duplicate_def ~file:ln.file ~lineno:ln.lineno
             ~msg:(Printf.sprintf "#def %s redefined with a different value" name) ();
       | _ -> Hashtbl.replace ctx.defs name v)
  | _ ->
      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
        ~msg:"#def requires NAME = expression" ()

let collect_defs ctx ?known lines =
  (* no #def anywhere (the ococ common case): return the list
     untouched instead of trim+rebuild per line.  [known] as in
     collect_macros; Some true may still be absent after macro-body
     removal, the full path below handles that correctly. *)
  if known = Some false then lines
  else if known = None
          && not (List.exists (fun ln -> starts_word ln.text "#def") lines)
  then lines
  else begin
    (* accumulator instead of cons+rev double pass (compile perf);
       starts_word skips leading whitespace in place, so only actual
       #def lines pay for the trim copy, and register_def receives
       the same trimmed text as before *)
    let out = line_buf_create () in
    List.iter
      (fun ln ->
         if first_non_ws ln.text = '#'
            && starts_word ln.text "#def" then
           register_def ctx ln (String.trim ln.text)
         else line_buf_push out ln)
      lines;
    line_buf_to_list out
  end

(* (first-char, length) gate over #def names: a token whose
   (first, len) pair is absent cannot be a def, so fold_defs skips
   the substring + hash lookup for it.  Cached against the defs
   table identity + size; register_def only grows the table. *)
let def_gate_cache : ((string, int64) Hashtbl.t * int * bytes) option ref =
  ref None

let def_gate ctx =
  let len = Hashtbl.length ctx.defs in
  match !def_gate_cache with
  | Some (tbl, l, gate) when tbl == ctx.defs && l = len -> gate
  | _ ->
      let gate = Bytes.make (256 * 128) '\000' in
      Hashtbl.iter
        (fun name _ ->
           let n = String.length name in
           if n > 0 then
             Bytes.set gate
               (Char.code name.[0] * 128 + min n 127) '\001')
        ctx.defs;
      def_gate_cache := Some (ctx.defs, len, gate);
      gate

let def_gate_hit gate text start len =
  len > 0
  && Bytes.get gate (Char.code text.[start] * 128 + min len 127) = '\001'

let fold_defs ctx text =
  (* compile perf: no #defs (the common ococ unit) returns the line
     untouched; with defs, the buffer is created lazily on the first
     actual replacement and the unchanged prefix is copied once, so
     lines mentioning no def name allocate nothing.  Output is
     byte-identical to the eager version, including the separator
     char copied after each token. *)
  if Hashtbl.length ctx.defs = 0 then text
  else begin
  let gate = def_gate ctx in
  let n = String.length text in
  let b = ref None in
  let buf () =
    match !b with
    | Some buf -> buf
    | None ->
        let buf = Buffer.create n in
        b := Some buf;
        buf
  in
  let in_q = ref false and esc = ref false in
  let i = ref 0 in
  while !i < n do
    let c = text.[!i] in
    if !esc then begin
      (match !b with Some buf -> Buffer.add_char buf c | None -> ());
      esc := false; incr i
    end
    else if c = '\\' && !in_q then begin
      (match !b with Some buf -> Buffer.add_char buf c | None -> ());
      esc := true; incr i
    end
    else if c = '"' then begin
      (match !b with Some buf -> Buffer.add_char buf c | None -> ());
      in_q := not !in_q; incr i
    end
    else if not !in_q && Util.is_ident_start c then begin
      let start = !i in
      let j = ref !i in
      while !j < n && (Util.is_ident_char text.[!j] || text.[!j] = '.') do incr j done;
      (* trailing dot belongs to following syntax, not the token *)
      let endpos = ref !j in
      while !endpos > start && text.[!endpos - 1] = '.' do decr endpos done;
      let tok_len = !endpos - start in
      let found =
        if def_gate_hit gate text start tok_len then
          Hashtbl.find_opt ctx.defs (String.sub text start tok_len)
        else None
      in
      (match found with
       | Some v ->
           let buf = buf () in
           if Buffer.length buf = 0 && start > 0 then
             Buffer.add_substring buf text 0 start;
           Buffer.add_string buf (Int64.to_string v);
           Buffer.add_char buf (if !endpos < n then text.[!endpos] else ' ')
       | None ->
           (match !b with
            | Some buf ->
                Buffer.add_substring buf text start tok_len;
                Buffer.add_char buf (if !endpos < n then text.[!endpos] else ' ')
            | None -> ()));
      i := !endpos + 1;
      if !endpos >= n then i := n
    end
    else begin
      (match !b with Some buf -> Buffer.add_char buf c | None -> ());
      incr i
    end
  done;
  match !b with Some buf -> Buffer.contents buf | None -> text
  end

(* ---------------- value / operand parsing ---------------- *)

let decode_string_literal ~file ~lineno s =
  (* s includes the surrounding quotes *)
  let n = String.length s in
  if n < 2 || s.[0] <> '"' || s.[n - 1] <> '"' then
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:"expected a quoted string literal" ();
  let b = Buffer.create n in
  let i = ref 1 in
  while !i < n - 1 do
    let c = s.[!i] in
    if c = '\\' && !i + 1 < n - 1 then begin
      let e = s.[!i + 1] in
      (match e with
       | 'n' -> Buffer.add_char b '\n'; i := !i + 2
       | 't' -> Buffer.add_char b '\t'; i := !i + 2
       | 'r' -> Buffer.add_char b '\r'; i := !i + 2
       | '0' -> Buffer.add_char b '\000'; i := !i + 2
       | '\\' -> Buffer.add_char b '\\'; i := !i + 2
       | '"' -> Buffer.add_char b '"'; i := !i + 2
       | 'x' when !i + 3 < n ->
           let hex = String.sub s (!i + 2) 2 in
           (try Buffer.add_char b (Char.chr (int_of_string ("0x" ^ hex)))
            with _ -> Buffer.add_char b e);
           i := !i + 4
       | _ -> Buffer.add_char b e; i := !i + 2)
    end
    else begin Buffer.add_char b c; incr i end
  done;
  Buffer.contents b

(* Decode an unquoted byte-escape sequence (\xNN, \n, ...) as used
   by [hex:] const literals: [hex:\\x01\\x00]. *)
let decode_escape_bytes ~file ~lineno s =
  let n = String.length s in
  let b = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\\' && !i + 1 < n then begin
      let e = s.[!i + 1] in
      (match e with
       | 'n' -> Buffer.add_char b '\n'; i := !i + 2
       | 't' -> Buffer.add_char b '\t'; i := !i + 2
       | 'r' -> Buffer.add_char b '\r'; i := !i + 2
       | '0' -> Buffer.add_char b '\000'; i := !i + 2
       | '\\' -> Buffer.add_char b '\\'; i := !i + 2
       | 'x' when !i + 3 < n ->
           let hex = String.sub s (!i + 2) 2 in
           (try Buffer.add_char b (Char.chr (int_of_string ("0x" ^ hex)))
            with _ ->
              trap_at Trap.Forbidden_syntax ~file ~lineno
                ~msg:"invalid \\x escape in hex literal" ());
           i := !i + 4
       | _ -> Buffer.add_char b e; i := !i + 2)
    end
    else begin Buffer.add_char b c; incr i end
  done;
  Buffer.contents b

let is_int_pattern s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then false
  else begin
    let start = if s.[0] = '-' || s.[0] = '+' then 1 else 0 in
    if start >= n then false
    else begin
      let hex =
        start + 1 < n && s.[start] = '0' &&
        (s.[start + 1] = 'x' || s.[start + 1] = 'X')
      in
      let i0 = if hex then start + 2 else start in
      if i0 >= n then false
      else begin
        let ok = ref true in
        let any_digit = ref false in
        for i = i0 to n - 1 do
          let c = s.[i] in
          if c >= '0' && c <= '9' then any_digit := true
          else if hex && ((c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) then
            any_digit := true
          else if c = '_' then ()
          else ok := false
        done;
        !ok && !any_digit
      end
    end
  end

let rec parse_value ctx tok ~file ~lineno =
  let tok = Util.trim_fast tok in
  if tok = "" then
    trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"empty operand" ();
  if tok.[0] = '"' then Text_lit (decode_string_literal ~file ~lineno tok)
  else if (Util.starts_with tok "&" || Util.starts_with tok "*")
          && Util.is_ident (String.trim (String.sub tok 1 (String.length tok - 1))) then begin
    let nm = String.trim (String.sub tok 1 (String.length tok - 1)) in
    if Hashtbl.mem ctx.consts nm then Const_ref nm else Reg nm
  end
  else begin
    (* strip a trailing " as TYPE" cast suffix used by typed
       literals in assign/op/call/store positions: [0 as i64] *)
    let tok =
      (* single-token operands (the common case) cannot carry an
         "as TYPE" suffix; skip the split_ws allocation *)
      if
        not
          (let rec has_ws i =
             i < String.length tok
             && (tok.[i] = ' ' || tok.[i] = '\t' || has_ws (i + 1))
           in
           has_ws 0)
      then tok
      else
        let toks = Util.split_ws tok in
        match toks with
        | [ v; "as"; _ty ] -> v
        | [ v; "to"; _ty ] -> v
        | _ -> tok
    in
    parse_value_atom ctx tok ~file ~lineno
  end

and parse_value_atom ctx tok ~file ~lineno =
  if tok.[0] = '"' then Text_lit (decode_string_literal ~file ~lineno tok)
  else if Util.is_ident tok then
    if Hashtbl.mem ctx.consts tok then Const_ref tok else Reg tok
  else if is_int_pattern tok then
    (match parse_int_token tok with
     | Some v -> Imm v
     | None ->
         trap_at Trap.Forbidden_syntax ~file ~lineno
           ~msg:(Printf.sprintf "bad integer literal '%s'" tok) ())
  else
    (try Float_lit (float_of_string tok)
     with _ ->
       (* dotted/qualified names and other atoms become text operands *)
       Text_lit tok)

let parse_base_offset tok ~file ~lineno =
  let tok = String.trim tok in
  (* find + or - that follows an identifier *)
  let n = String.length tok in
  let base_end =
    let rec go i = if i < n && Util.is_ident_char tok.[i] then go (i + 1) else i in
    go 0
  in
  if base_end = 0 || not (Util.is_ident_start tok.[0]) then
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:(Printf.sprintf "invalid base operand '%s'" tok) ();
  let base = String.sub tok 0 base_end in
  let idx = ref base_end in
  while !idx < n && (tok.[!idx] = ' ' || tok.[!idx] = '\t') do incr idx done;
  if !idx >= n then (base, 0L)
  else begin
    let c = tok.[!idx] in
    if c <> '+' && c <> '-' then
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:(Printf.sprintf "invalid base+offset '%s'" tok) ();
    let offs = String.trim (String.sub tok (!idx + 1) (n - !idx - 1)) in
    match parse_int_token ((if c = '-' then "-" else "") ^ offs) with
    | Some v -> (base, v)
    | None ->
        trap_at Trap.Forbidden_syntax ~file ~lineno
          ~msg:(Printf.sprintf "offset '%s' is not a constant (#def or integer expected; use ptr_add for register offsets)" offs) ()
  end

let dummy_inst =
  { body = Early_return; source_line = 0; expanded_line = 0;
    upstream = None; origin_file = ""; raw_text = ""; from_macro = false }

let append_inst ctx ln body raw =
  ctx.expanded_counter <- ctx.expanded_counter + 1;
  let inst =
    { body;
      source_line = ln.lineno;
      expanded_line = ctx.expanded_counter;
      upstream = ctx.pending_upstream;
      origin_file = ln.file;
      raw_text = raw;
      from_macro = ctx.macro_depth > 0 }
  in
  ctx.pending_upstream <- None;
  if ctx.inst_count = Array.length ctx.inst_buf then begin
    let nb = Array.make (max 1024 (2 * ctx.inst_count)) inst in
    Array.blit ctx.inst_buf 0 nb 0 ctx.inst_count;
    ctx.inst_buf <- nb
  end;
  ctx.inst_buf.(ctx.inst_count) <- inst;
  ctx.inst_count <- ctx.inst_count + 1

let parse_ty tok ~file ~lineno =
  match parse_nominal_type tok with
  | Ok (ty, _) -> ty
  | Error _ ->
      trap_at Trap.Unsupported_type ~file ~lineno
        ~msg:(Printf.sprintf "unsupported type '%s'" (String.trim tok)) ()

(* sci atomic.zig isAtomicValueType: integer and ptr only.  Float,
   void, blob_handle and v128 atomics are UnsupportedType, not a
   width-coerced integer access. *)
let check_atomic_ty ty ~file ~lineno =
  match ty with
  | I1 | I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64 | Ptr -> ty
  | Void | F32 | F64 | Blob_handle | V128 ->
      trap_at Trap.Unsupported_type ~file ~lineno
        ~msg:(Printf.sprintf
                "atomic value type '%s' is not supported (integer or ptr only)"
                (prim_type_name ty)) ()

let parse_atomic_ty tok ~file ~lineno =
  check_atomic_ty (parse_ty tok ~file ~lineno) ~file ~lineno

(* Split trailing "as TYPE" from an operand token sequence. *)
let split_as_type toks =
  let rec find_rev = function
    | [] -> None
    | [ "as"; ty ] -> Some ty
    | [ "to"; ty ] -> Some ty
    | _ :: r -> find_rev r
  in
  match find_rev toks with
  | Some ty ->
      let rec drop_last2 = function
        | [] -> []
        | [ _; _ ] -> []
        | x :: r -> x :: drop_last2 r
      in
      (drop_last2 toks, Some ty)
  | None -> (toks, None)

let split_ordering_suffix toks =
  let rec go acc = function
    | [] -> (List.rev acc, [])
    | x :: r ->
        (match parse_ordering x with
         | Some _ -> (List.rev acc, x :: r)
         | None -> go (x :: acc) r)
  in
  go [] toks

let parse_call_args ctx args_text ~file ~lineno =
  let args_text = String.trim args_text in
  if args_text = "" then []
  else
    Util.map
      (fun raw ->
         let raw = String.trim raw in
         let mut_borrow = starts_word raw "&mut" in
         let (acap, rest) =
           if mut_borrow then
             (Borrow, String.trim (String.sub raw 4 (String.length raw - 4)))
           else if Util.starts_with raw "&" then
             (Borrow, String.trim (String.sub raw 1 (String.length raw - 1)))
           else if Util.starts_with raw "^" then
             (Move, String.trim (String.sub raw 1 (String.length raw - 1)))
           else if Util.starts_with raw "*" then
             (Raw, String.trim (String.sub raw 1 (String.length raw - 1)))
           else (By_value, raw)
         in
         let aval =
           if acap = Borrow && Util.is_ident rest && Hashtbl.mem ctx.consts rest
           then Const_ref rest
           else parse_value ctx rest ~file ~lineno
         in
         { acap; aval })
      (Util.split_top_level args_text ',')

let find_matching_paren s open_idx =
  let n = String.length s in
  let depth = ref 0 and in_q = ref false and esc = ref false in
  let rec go i =
    if i >= n then None
    else
      let c = s.[i] in
      if !esc then begin esc := false; go (i + 1) end
      else if c = '\\' && !in_q then begin esc := true; go (i + 1) end
      else if c = '"' then begin in_q := not !in_q; go (i + 1) end
      else if not !in_q && c = '(' then begin incr depth; go (i + 1) end
      else if not !in_q && c = ')' then begin
        decr depth;
        if !depth = 0 then Some i else go (i + 1)
      end
      else go (i + 1)
  in
  go open_idx

(* Parse "[dst =] call ..."/"[dst =] call_indirect ..." RHS text. *)
let parse_call_rhs ctx rhs ~file ~lineno =
  let rhs = String.trim rhs in
  let indirect = Util.starts_with rhs "call_indirect" in
  let kw = if indirect then "call_indirect" else "call" in
  if not (starts_word rhs kw) then
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:(Printf.sprintf "expected '%s ...'" kw) ();
  let rest = String.trim (String.sub rhs (String.length kw) (String.length rhs - String.length kw)) in
  let open_idx =
    let n = String.length rest in
    let rec go i in_q esc =
      if i >= n then None
      else
        let c = rest.[i] in
        if esc then go (i + 1) in_q false
        else if c = '\\' && in_q then go (i + 1) in_q true
        else if c = '"' then go (i + 1) (not in_q) false
        else if c = '(' && not in_q then Some i
        else go (i + 1) in_q false
    in
    go 0 false true
  in
  match open_idx with
  | None ->
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:"call requires an argument list" ();
  | Some oi ->
      let close =
        match find_matching_paren rest oi with
        | Some c -> c
        | None ->
            trap_at Trap.Forbidden_syntax ~file ~lineno
              ~msg:"unbalanced parentheses in call" ();
      in
      let callee_text = String.trim (String.sub rest 0 oi) in
      let args_text = String.sub rest (oi + 1) (close - oi - 1) in
      let tail = String.trim (String.sub rest (close + 1) (String.length rest - close - 1)) in
      let carried_sig =
        if indirect && tail <> "" then begin
          let t =
            if Util.starts_with tail ":" then String.trim (String.sub tail 1 (String.length tail - 1))
            else tail
          in
          let t =
            if String.length t >= 2 && t.[0] = '(' && t.[String.length t - 1] = ')' then
              String.sub t 1 (String.length t - 2)
            else t
          in
          Some (String.trim t)
        end
        else None
      in
      let args = parse_call_args ctx args_text ~file ~lineno in
      if indirect then begin
        let fn =
          if Util.is_ident callee_text then
            if Hashtbl.mem ctx.consts callee_text then Const_ref callee_text
            else Reg callee_text
          else parse_value ctx callee_text ~file ~lineno
        in
        (fn, args, carried_sig)
      end
      else begin
        let fname =
          let nm =
            if Util.starts_with callee_text "@" then
              String.sub callee_text 1 (String.length callee_text - 1)
            else callee_text
          in
          nm
        in
        if not (Util.is_ident fname) && not (Util.starts_with fname "\"") then
          trap_at Trap.Forbidden_syntax ~file ~lineno
            ~msg:(Printf.sprintf "invalid callee '%s'" callee_text) ();
        (Reg fname, args, carried_sig)
      end

let value_of_text ctx tok ~file ~lineno = parse_value ctx tok ~file ~lineno

(* ---------------- function headers ---------------- *)

let parse_param _ctx frag ~file ~lineno =
  let frag = String.trim frag in
  if frag = "" then
    trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"empty parameter" ();
  let (pcap, rest) = parse_cap_prefix frag in
  match Util.split_once_outside_quotes rest ':' with
  | _, None ->
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:"parameter requires ': type'" ();
  | (nm, Some ty_text) ->
      let nm = String.trim nm in
      if not (Util.is_ident nm) then
        trap_at Trap.Forbidden_syntax ~file ~lineno
          ~msg:(Printf.sprintf "invalid parameter name '%s'" nm) ();
      let ty_text = String.trim ty_text in
      (match parse_nominal_type ty_text with
       | Ok (ty, nominal) -> { pname = nm; pty = ty; pcap; pnominal = nominal }
       | Error _ ->
           trap_at Trap.Unsupported_type ~file ~lineno
             ~msg:(Printf.sprintf "unsupported parameter type '%s'" ty_text) ())

let header_kind_of_prefix t =
  if starts_word t "@ffi_wrapper" then Some (Ffi_wrapper, "@ffi_wrapper")
  else if starts_word t "@extern" then Some (External, "@extern")
  else if starts_word t "@export" then Some (Exported, "@export")
  else if starts_word t "@test" then Some (Test_func, "@test")
  else if starts_word t "@gpu" then Some (Gpu, "@gpu")
  else if Util.starts_with t "@" && not (starts_word t "@const") then
    Some (Normal, "@")
  else None

(* Capability-contract metadata (SLA @capability/@fails lowering):
   [contract <id> cap_fs|cap_net|fails line <n>] registrations,
   [handle fails=<kinds> from contract:<id>:<n>|entry_policy]
   discharges, [assume_cap cap_fs|cap_net from contract:<id>:<n>]
   root grants and the header [-> T fails <kinds>] suffix are
   checker metadata over the token parameters the frontend
   already emits as nominal [cap_fs(i64)] scalars.  The
   flattener validates the exact generated shapes and passes
   them through as no-ops (assume binds the same literal 0 a
   renounced cap passes); malformed metadata still traps.
   Semantic enforcement stays with the SLA frontend checks and
   the BEAR cap-contract checker. *)
let contract_fails_kinds_ok s =
  s = "none"
  || (s <> ""
      && List.for_all
           (fun k ->
              List.mem k [ "io"; "net"; "oom"; "parse"; "arith"; "unknown" ])
           (String.split_on_char ',' s))

let contract_ref_ok s =
  (* contract:<id>:<line> *)
  match String.split_on_char ':' s with
  | [ "contract"; id; n ] ->
      Util.is_ident id
      && n <> ""
      && (let rec digits i =
            i >= String.length n
            || (n.[i] >= '0' && n.[i] <= '9' && digits (i + 1))
          in
          digits 0)
  | _ -> false

let contract_line_ok t =
  match Util.split_ws t with
  | [ "contract"; id; kind; "line"; n ] ->
      Util.is_ident id
      && List.mem kind [ "cap_fs"; "cap_net"; "fails" ]
      && contract_ref_ok ("contract:" ^ id ^ ":" ^ n)
  | _ -> false

let _handle_line_ok t =
  match Util.split_ws t with
  | [ "handle"; fails; "from"; src ] ->
      Util.starts_with fails "fails="
      && contract_fails_kinds_ok
           (String.sub fails 6 (String.length fails - 6))
      && (src = "entry_policy" || contract_ref_ok src)
  | _ -> false
(* [fails io,net] / [fails none] clause (cap-contract unit 3).
   Returns the mask; unknown kind / [none] mixed with kinds /
   duplicates are forbidden syntax, never silently dropped. *)
let parse_fails_list text ~file ~lineno =
  let parts = String.split_on_char ',' (String.trim text) in
  if parts = [ "none" ] then 0
  else begin
    let mask = ref 0 in
    List.iter
      (fun part ->
         match List.assoc_opt part Syntax.fails_kind_bits with
         | Some bit when !mask land bit = 0 -> mask := !mask lor bit
         | _ ->
             trap_at Trap.Forbidden_syntax ~file ~lineno
               ~msg:
                 (Printf.sprintf
                    "invalid fails kind '%s' (want comma list of                      io,net,oom,parse,arith,unknown or none)"
                    part)
               ())
      parts;
    !mask
  end

let parse_header ctx ln ~entry =
  let t = String.trim ln.text in
  let (kind, prefix) =
    match header_kind_of_prefix t with
    | Some x -> x
    | None ->
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:(Printf.sprintf "unrecognized declaration '%s'" t) ()
  in
  (* colon-less @export lines are cross-unit contract declarations
     (.sai sidecars / frontend cross-unit decls, muse 78808): keep
     them as Exported_decl, bodiless like @extern but references
     emit sa_f_<name> instead of the bare name *)
  let (kind, require_colon) =
    if kind = Exported && not (Util.ends_with t ":")
    then (Exported_decl, false)
    else (kind, kind <> External)
  in
  let body =
    let b = String.sub t (String.length prefix) (String.length t - String.length prefix) in
    let b = String.trim b in
    if require_colon then begin
      let n = String.length b in
      if n = 0 || b.[n - 1] <> ':' then
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:"function definition header must end with ':'" ();
      String.trim (String.sub b 0 (n - 1))
    end
    else if Util.ends_with b ":" then
      String.trim (String.sub b 0 (String.length b - 1))
    else b
  in
  let (body, ignored, should_panic) =
    if kind = Test_func then begin
      let rest = ref (String.trim body) in
      let ign = ref false and sp = ref false in
      let changed = ref true in
      while !changed do
        changed := false;
        let toks = Util.split_ws !rest in
        (match toks with
         | "ignored" :: _ when not !ign ->
             ign := true; changed := true;
             rest := String.trim (String.sub !rest 7 (String.length !rest - 7))
         | "should_panic" :: _ when not !sp ->
             sp := true; changed := true;
             rest := String.trim (String.sub !rest 12 (String.length !rest - 12))
         | _ -> ())
      done;
      (!rest, !ign, !sp)
    end
    else (body, false, false)
  in
  let open_idx =
    match Util.split_once_outside_quotes body '(' with
    | _, None ->
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:"missing '(' in function header" ();
    | before, Some _ ->
        (* The parameter list opens at the first '(' outside
           quotes; a quoted @test name may itself contain
           parentheses (referee test names do), which must not
           be mistaken for the parameter list. *)
        String.length before
  in
  let name_text = String.trim (String.sub body 0 open_idx) in
  if kind <> Test_func && not (Util.is_ident name_text) then
    trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
      ~msg:(Printf.sprintf "invalid function name '%s'" name_text) ();
  if kind = Test_func && (String.length name_text < 2 || name_text.[0] <> '"') then
    trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
      ~msg:"@test name must be a quoted string" ();
  let close =
    match find_matching_paren body open_idx with
    | Some c -> c
    | None ->
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:"unbalanced '(' in function header" ()
  in
  let params_text = String.trim (String.sub body (open_idx + 1) (close - open_idx - 1)) in
  let tail = String.trim (String.sub body (close + 1) (String.length body - close - 1)) in
  (* optional trailing [fails io,net] clause after the return type
     (or alone for a void function: [@f() fails io:]) *)
  let (tail, fails_declared) =
    let split_fails s =
      (* find " fails " / trailing " fails" word boundary *)
      let n = String.length s in
      let rec go i =
        if i + 6 > n then None
        else if String.sub s i 6 = " fails"
                && (i + 6 = n || s.[i + 6] = ' ' || s.[i + 6] = '\t')
        then Some i
        else go (i + 1)
      in
      go 0
    in
    if Util.starts_with tail "fails " || tail = "fails" then
      ("", Some (parse_fails_list
                   (String.sub tail 5 (String.length tail - 5))
                   ~file:ln.file ~lineno:ln.lineno))
    else
      match split_fails tail with
      | Some i ->
          (String.trim (String.sub tail 0 i),
           Some (parse_fails_list
                   (String.sub tail (i + 6) (String.length tail - i - 6))
                   ~file:ln.file ~lineno:ln.lineno))
      | None -> (tail, None)
  in
  let (return_cap, return_ty, return_nominal, return_fallible) =
    if tail = "" then (None, Void, None, false)
    else if not (Util.starts_with tail "->") then
      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
        ~msg:"expected '-> type' in function header" ()
    else begin
      let rt = String.trim (String.sub tail 2 (String.length tail - 2)) in
      (* contract metadata suffix: [-> T fails <kinds>] *)
      let rt =
        match Util.split_ws rt with
        | [ ty; "fails"; kinds ] ->
            if not (contract_fails_kinds_ok kinds) then
              trap_at Trap.Forbidden_syntax ~file:ln.file
                ~lineno:ln.lineno
                ~msg:(Printf.sprintf "invalid fails kinds '%s'" kinds) ();
            ty
        | toks when List.mem "fails" toks ->
            trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
              ~msg:"malformed fails suffix in function header" ()
        | _ -> rt
      in
      let (fallible, rt) =
        let n = String.length rt in
        if n > 0 && rt.[n - 1] = '!' then
          (true, String.trim (String.sub rt 0 (n - 1)))
        else (false, rt)
      in
      let (rcap_opt, rest) =
        let (c, r) = parse_cap_prefix rt in
        if c = By_value then (None, r) else (Some c, r)
      in
      let rest = String.trim rest in
      if rest <> "" && (rest.[0] = '*' || rest.[0] = '&' || rest.[0] = '^') then
        (rcap_opt, Ptr, None, fallible)
      else
        (match parse_nominal_type rest with
         | Ok (ty, nominal) -> (rcap_opt, ty, nominal, fallible)
         | Error _ ->
             trap_at Trap.Unsupported_type ~file:ln.file ~lineno:ln.lineno
               ~msg:(Printf.sprintf "unsupported return type '%s'" rest) ())
    end
  in
  let (params, is_variadic) =
    if params_text = "" then ([], false)
    else begin
      let frags = Util.split_top_level params_text ',' in
      let params = ref [] and variadic = ref false in
      List.iteri
        (fun idx frag ->
           let frag = String.trim frag in
           if frag = "..." then begin
             if idx <> List.length frags - 1 || !params = [] then
               trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                 ~msg:"'...' variadic marker must be last and follow a fixed parameter" ();
             variadic := true
           end
           else params := parse_param ctx frag ~file:ln.file ~lineno:ln.lineno :: !params)
        frags;
      (List.rev !params, !variadic)
    end
  in
  ctx.sig_counter <- ctx.sig_counter + 1;
  { fid = ctx.sig_counter - 1;
    fname = name_text;
    params;
    fkind = kind;
    return_cap;
    return_ty;
    return_nominal;
    return_fallible;
    fails_declared;
    entry;
    is_variadic;
    ignored;
    should_panic }

(* ---------------- line classification ---------------- *)

(* Zero-copy: trim bounds in place, last-char ':' vetoes almost
   every ordinary line in O(1); ident checked over the range.
   Whitespace set matches String.trim, so untrimmed input keeps
   the old semantics (callers still pass trimmed text). *)
let is_label_line t =
  let n = String.length t in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' in
  let a = ref 0 and b = ref n in
  while !a < !b && is_ws t.[!a] do incr a done;
  while !b > !a && is_ws t.[!b - 1] do decr b done;
  !b - !a >= 2 && t.[!b - 1] = ':' && Util.is_ident_range t !a (!b - 1)

(* A store value may carry the ^ move prefix: store base+off, ^reg
   moves ownership into memory (sci design: store r+O, ^S).
   parse_value alone would make ^reg a Text_lit and the referee
   would never transfer ownership, reporting a spurious
   MemoryLeak (slanginx) and emitting a text-label address. *)
let parse_move_value ctx vtext ~file ~lineno =
  let vtrim = String.trim vtext in
  if Util.starts_with vtrim "^" then begin
    let reg = String.trim (String.sub vtrim 1 (String.length vtrim - 1)) in
    if not (Util.is_ident reg) then
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:"store move value requires a register: ^reg" ();
    (true, Reg reg)
  end
  else (false, value_of_text ctx vtext ~file ~lineno)

let parse_store_like ctx rhs ~kind ~file ~lineno =
  (* rhs after "store": BASE+OFF, VALUE [as TY] ; atomic_store handled by caller *)
  ignore kind;
  let parts = Util.split_top_level rhs ',' in
  (if List.length parts < 2 then
     trap_at Trap.Forbidden_syntax ~file ~lineno
       ~msg:"store requires: store base+off, value [as type]" ());
  let base_tok = String.trim (List.nth parts 0) in
  let (base, offset) = parse_base_offset base_tok ~file ~lineno in
  let rest =
    String.concat ", " (Util.drop 1 parts)
  in
  let toks = Util.split_ws rest in
  let (vtoks, ty_opt) = split_as_type toks in
  let vtext = String.concat " " vtoks in
  let (move, value) = parse_move_value ctx vtext ~file ~lineno in
  let ty = Option.map (fun t -> parse_ty t ~file ~lineno) ty_opt in
  (base, offset, value, ty, move)

let classify_assignment ctx ln lhs rhs =
  let file = ln.file and lineno = ln.lineno in
  let lhs_names =
    if String.contains lhs ',' then
      Util.map Util.trim_fast (Util.split_on_char ',' lhs)
    else [ Util.trim_fast lhs ]
  in
  let rhs = Util.trim_fast rhs in
  let first_word =
    Util.first_word rhs
  in
  let rest_of kw =
    (* trimmed bounds in place: sub+trim copied the tail twice *)
    let n = String.length rhs in
    let a = ref (String.length kw) and b = ref n in
    while !a < !b && (rhs.[!a] = ' ' || rhs.[!a] = '\t' || rhs.[!a] = '\r') do
      incr a
    done;
    while !b > !a
          && (rhs.[!b - 1] = ' ' || rhs.[!b - 1] = '\t' || rhs.[!b - 1] = '\r'
              || rhs.[!b - 1] = '\n' || rhs.[!b - 1] = '\012')
    do
      decr b
    done;
    if !a = 0 && !b = n then rhs else String.sub rhs !a (!b - !a)
  in
  let one_dst () =
    match lhs_names with
    | [ d ] -> d
    | _ ->
        trap_at Trap.Forbidden_syntax ~file ~lineno
          ~msg:"expected a single destination register" ()
  in
  let dst =
    if first_word = "cmpxchg" then
      (match lhs_names with [ d ] | d :: _ -> d | [] -> one_dst ())
    else one_dst ()
  in
  if first_word = "alloc" || first_word = "alloc_nozero" then
    (* alloc_nozero N: frontend proves every byte is stored before
       any read (komodo startup); backend may skip whole-class
       zeroing.  Contents before stores are unspecified. *)
    append_inst ctx ln (Alloc { dst; size = value_of_text ctx (rest_of first_word) ~file ~lineno; stack = false; arena = false; nozero = first_word = "alloc_nozero" }) ln.text
  else if first_word = "arena_alloc" || first_word = "arena_alloc_nozero" then
    (* arena_alloc N: ownership transfers to the arena/GC at birth.
       Referee never demands !p (no MemoryLeak) and no backend ever
       recycles the block on !p; reclaimed whole-arena only.  This is
       the sanctioned escape shape for GC-heap allocators (komodo
       59991): derived pointers may outlive the root register. *)
    append_inst ctx ln (Alloc { dst; size = value_of_text ctx (rest_of first_word) ~file ~lineno; stack = false; arena = true; nozero = first_word = "arena_alloc_nozero" }) ln.text
  else if first_word = "stack_alloc" then
    append_inst ctx ln (Alloc { dst; size = value_of_text ctx (rest_of "stack_alloc") ~file ~lineno; stack = true; arena = false; nozero = false }) ln.text
  else if first_word = "load" || first_word = "take" then begin
    let is_take = first_word = "take" in
    let rest = rest_of first_word in
    let toks = Util.split_ws rest in
    let (btoks, ty_opt) = split_as_type toks in
    let btext = String.concat " " btoks in
    let (base, offset) = parse_base_offset btext ~file ~lineno in
    let ty =
      match ty_opt with Some t -> parse_ty t ~file ~lineno | None -> I64
    in
    append_inst ctx ln (Load { dst; base; offset; ty; is_take }) ln.text
  end
  else if first_word = "call" || first_word = "call_indirect" then begin
    let (fnv, args, carried) = parse_call_rhs ctx rhs ~file ~lineno in
    match fnv with
    | Reg fname ->
        let body =
          if first_word = "call_indirect" then
            Call_indirect { dst = Some dst; fn = Reg fname; args; carried_sig = carried }
          else Call { dst = Some dst; func = fname; args }
        in
        append_inst ctx ln body ln.text
    | other ->
        append_inst ctx ln
          (Call_indirect { dst = Some dst; fn = other; args; carried_sig = carried })
          ln.text
  end
  else if first_word = "atomic_load" then begin
    let rest = rest_of "atomic_load" in
    let toks0 = Util.split_ws rest in
    let (toks1, ords1) = split_ordering_suffix toks0 in
    let (btoks, ty_opt) = split_as_type toks1 in
    let (base, offset) = parse_base_offset (String.concat " " btoks) ~file ~lineno in
    let ty = match ty_opt with Some t -> parse_atomic_ty t ~file ~lineno | None -> U64 in
    let ordering =
      match ords1 with
      | [ o ] -> (match parse_ordering o with Some x -> x | None -> Seq_cst)
      | _ -> Seq_cst
    in
    append_inst ctx ln (Atomic_load { dst; base; offset; ty; ordering }) ln.text
  end
  else if Util.starts_with first_word "atomic_rmw_" && first_word <> "atomic_rmw" then begin
    let opname = String.sub first_word 11 (String.length first_word - 11) in
    let rmw_op =
      match parse_rmw_op opname with
      | Some o -> o
      | None ->
          trap_at Trap.Forbidden_syntax ~file ~lineno
            ~msg:(Printf.sprintf "unknown atomic_rmw op '%s'" opname) ()
    in
    let rest = rest_of first_word in
    let parts = Util.split_top_level rest ',' in
    if List.length parts < 2 then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"atomic_rmw requires base+off, value" ();
    let (base, offset) = parse_base_offset (String.trim (List.nth parts 0)) ~file ~lineno in
    let rest2 = String.trim (List.nth parts 1) in
    let toks0 = Util.split_ws rest2 in
    let (toks1, ords) = split_ordering_suffix toks0 in
    let (vtoks, ty_opt) = split_as_type toks1 in
    let value = value_of_text ctx (String.concat " " vtoks) ~file ~lineno in
    let ordering =
      match ords with [ o ] -> (match parse_ordering o with Some x -> x | None -> Seq_cst) | _ -> Seq_cst
    in
    let ty = Option.map (fun t -> parse_atomic_ty t ~file ~lineno) ty_opt in
    append_inst ctx ln (Atomic_rmw { dst; base; offset; value; rmw_op; ordering; ty }) ln.text
  end
  else if first_word = "cmpxchg" then begin
    let (dst', ok') =
      match lhs_names with
      | [ d ] -> (d, None)
      | [ d; o ] -> (d, Some o)
      | _ ->
          trap_at Trap.Forbidden_syntax ~file ~lineno
            ~msg:"cmpxchg destination is 'dst' or 'dst, ok'" ()
    in
    let rest = rest_of "cmpxchg" in
    let parts = Util.split_top_level rest ',' in
    if List.length parts < 3 then
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:"cmpxchg requires base+off, expected, new" ();
    let (base, offset) = parse_base_offset (String.trim (List.nth parts 0)) ~file ~lineno in
    let expected = value_of_text ctx (String.trim (List.nth parts 1)) ~file ~lineno in
    let third = String.trim (List.nth parts 2) in
    let toks0 = Util.split_ws third in
    let (toks1, ords) = split_ordering_suffix toks0 in
    let (vtoks, ty_opt) = split_as_type toks1 in
    let new_value = value_of_text ctx (String.concat " " vtoks) ~file ~lineno in
    let (succ, fail) =
      match ords with
      | [ a; b ] ->
          (Option.map (fun x -> x) (parse_ordering a), parse_ordering b)
      | [ a ] -> (parse_ordering a, None)
      | _ -> (None, None)
    in
    let ty = Option.map (fun t -> parse_atomic_ty t ~file ~lineno) ty_opt in
    (* sci atomic.zig cmpxchgFailureAllowed, with its defaults:
       no ordering -> (seq_cst, acquire); one ordering X ->
       (X, acquire); two -> (success, failure) as written *)
    let (eff_succ, eff_fail) =
      match (succ, fail) with
      | Some so, Some fo -> (so, fo)
      | Some so, None -> (so, Acquire)
      | None, Some fo -> (Seq_cst, fo)
      | None, None -> (Seq_cst, Acquire)
    in
    let allowed =
      match eff_succ with
      | Relaxed -> eff_fail = Relaxed
      | Acquire | Acq_rel -> eff_fail = Relaxed || eff_fail = Acquire
      | Release -> eff_fail = Relaxed
      | Seq_cst ->
          eff_fail = Relaxed || eff_fail = Acquire || eff_fail = Seq_cst
    in
    if not allowed then
      trap_at Trap.Invalid_atomic_ordering ~file ~lineno
        ~msg:"invalid cmpxchg ordering combination" ();
    append_inst ctx ln
      (Cmpxchg { dst = dst'; ok = ok'; base; offset; expected; new_value; ty;
                 succ_ordering = succ; fail_ordering = fail })
      ln.text
  end
  else if first_word = "ptr_add" then begin
    let rest = rest_of "ptr_add" in
    let parts = Util.split_top_level rest ',' in
    if List.length parts <> 2 then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"ptr_add requires base, offset" ();
    let base = String.trim (List.nth parts 0) in
    if not (Util.is_ident base) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"ptr_add base must be a register" ();
    let off = value_of_text ctx (String.trim (List.nth parts 1)) ~file ~lineno in
    append_inst ctx ln (Ptr_add { dst; base; off }) ln.text
  end
  else if Util.starts_with rhs "&mut" && (String.length rhs = 4 || rhs.[4] = ' ' || rhs.[4] = '\t') then begin
    let src = String.trim (String.sub rhs 4 (String.length rhs - 4)) in
    if not (Util.is_ident src) && not (Hashtbl.mem ctx.consts src) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"borrow source must be a register or @const" ();
    append_inst ctx ln (Borrow { dst; src; mut = true }) ln.text
  end
  else if Util.starts_with rhs "&" && not (Util.starts_with rhs "&@") then begin
    let src = String.trim (String.sub rhs 1 (String.length rhs - 1)) in
    if not (Util.is_ident src) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"borrow source must be a register" ();
    append_inst ctx ln (Borrow { dst; src; mut = false }) ln.text
  end
  else if Util.starts_with rhs "*" && Util.is_ident (String.trim (String.sub rhs 1 (String.length rhs - 1))) then begin
    let src = String.trim (String.sub rhs 1 (String.length rhs - 1)) in
    append_inst ctx ln (Raw_cast { dst; src }) ln.text
  end
  else if Util.starts_with rhs "^" then begin
    let srcv = value_of_text ctx (String.trim (String.sub rhs 1 (String.length rhs - 1))) ~file ~lineno in
    append_inst ctx ln (Assign { dst; src = srcv }) ln.text
  end
  else if Util.starts_with rhs "?" then begin
    let src = String.trim (String.sub rhs 1 (String.length rhs - 1)) in
    if not (Util.is_ident src) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"? source must be a register" ();
    append_inst ctx ln (Try_op { dst; src }) ln.text
  end
  else if first_word = "assume_cap" then begin
    (* root cap grant metadata: bind the token register to the
       same literal 0 a renounced cap passes *)
    (match Util.split_ws rhs with
     | [ "assume_cap"; kind; "from"; src ]
       when List.mem kind [ "cap_fs"; "cap_net" ]
            && contract_ref_ok src -> ()
     | _ ->
         trap_at Trap.Forbidden_syntax ~file ~lineno
           ~msg:"malformed assume_cap contract grant" ());
    append_inst ctx ln (Assign { dst; src = Imm 0L }) ln.text
  end
  else if first_word = "assume_safe" then begin
    let src = String.trim (rest_of "assume_safe") in
    append_inst ctx ln (Assume_safe { dst; src }) ln.text
  end
  else if first_word = "assume_borrow" then begin
    let rest = rest_of "assume_borrow" in
    let parts = Util.split_top_level rest ',' in
    let src = String.trim (List.nth parts 0) in
    let mut = List.length parts > 1 && String.trim (List.nth parts 1) = "mut" in
    append_inst ctx ln (Assume_borrow { dst; src; mut }) ln.text
  end
  else if first_word = "rdtsc" then
    append_inst ctx ln (Rdtsc dst) ln.text
  else if first_word = "va_arg" then begin
    let rest = rest_of "va_arg" in
    let inner =
      let r = String.trim rest in
      if Util.starts_with r "(" && Util.ends_with r ")" then
        String.sub r 1 (String.length r - 2)
      else r
    in
    let operands = Util.split_top_level_trimmed inner ',' in
    append_inst ctx ln (Va_op { what = "va_arg"; operands }) ln.text
  end
  else
    (match parse_op_kind first_word with
     | Some op when List.length lhs_names = 1 && first_word <> "alloc" ->
         let rest = rest_of first_word in
         (* fast path (compile perf): no quotes, so the trailing
            as/to TYPE suffix and comma split can be done on the
            raw text instead of split_ws + concat + re-split,
            which copied every operand three times.  Suffix
            semantics match split_as_type on split_ws tokens:
            last token is the type, second-last is as/to. *)
         let (arg_toks, ty_opt) =
           if (let rec has i =
               i < String.length rest
               && (rest.[i] = '"' || rest.[i] = '(' || has (i + 1))
             in
             has 0) then begin
             let toks0 = Util.split_ws rest in
             let (toks1, ty_opt) = split_as_type toks0 in
             let arg_text = String.concat " " toks1 in
             let arg_toks =
               if String.trim arg_text = "" then []
               else Util.split_top_level_trimmed arg_text ','
             in
             (arg_toks, ty_opt)
           end
           else begin
             let n = String.length rest in
             let is_ws c = c = ' ' || c = '\t' || c = '\r' in
             (* bounds of last two whitespace tokens *)
             let b2 = ref n in
             while !b2 > 0 && is_ws rest.[!b2 - 1] do decr b2 done;
             let a2 = ref !b2 in
             while !a2 > 0 && not (is_ws rest.[!a2 - 1]) do decr a2 done;
             let b1 = ref !a2 in
             while !b1 > 0 && is_ws rest.[!b1 - 1] do decr b1 done;
             let a1 = ref !b1 in
             while !a1 > 0 && not (is_ws rest.[!a1 - 1]) do decr a1 done;
             let word_is a b w =
               b - a = String.length w
               && (let rec eq j = j >= b - a || (rest.[a + j] = w.[j] && eq (j + 1)) in
                   eq 0)
             in
             let (arg_end, ty_opt) =
               if !a2 < !b2 && !a1 < !b1
                  && (word_is !a1 !b1 "as" || word_is !a1 !b1 "to")
               then (!a1, Some (String.sub rest !a2 (!b2 - !a2)))
               else (n, None)
             in
             let arg_text =
               if arg_end = n then rest else String.sub rest 0 arg_end
             in
             let arg_toks =
               if Util.trim_fast arg_text = "" then []
               else Util.split_top_level_trimmed arg_text ','
             in
             (arg_toks, ty_opt)
           end
         in
         let target_ty = Option.map (fun t -> parse_ty t ~file ~lineno) ty_opt in
         (* match operands directly: get idx re-ran List.length and
            List.nth per operand.  Present operands are still parsed
            left-to-right before any arity trap, as before. *)
         let v tok = value_of_text ctx tok ~file ~lineno in
         if op_is_unary op then
           (match arg_toks with
            | a :: _ ->
                append_inst ctx ln (Op { dst; op; a = v a; b = None; c = None; target_ty }) ln.text
            | [] ->
                trap_at Trap.Forbidden_syntax ~file ~lineno
                  ~msg:(Printf.sprintf "unary op '%s' needs an operand" first_word) ())
         else if op_is_ternary op then
           (match arg_toks with
            | a :: b :: c :: _ ->
                let a = v a in let b = v b in let c = v c in
                append_inst ctx ln (Op { dst; op; a; b = Some b; c = Some c; target_ty }) ln.text
            | a :: b :: [] ->
                ignore (v a); ignore (v b);
                trap_at Trap.Forbidden_syntax ~file ~lineno
                  ~msg:(Printf.sprintf "op '%s' needs three operands" first_word) ()
            | a :: [] ->
                ignore (v a);
                trap_at Trap.Forbidden_syntax ~file ~lineno
                  ~msg:(Printf.sprintf "op '%s' needs three operands" first_word) ()
            | [] ->
                trap_at Trap.Forbidden_syntax ~file ~lineno
                  ~msg:(Printf.sprintf "op '%s' needs three operands" first_word) ())
         else
           (match arg_toks with
            | a :: b :: _ ->
                let a = v a in let b = v b in
                append_inst ctx ln (Op { dst; op; a; b = Some b; c = None; target_ty }) ln.text
            | [ a ] ->
                (* unary-looking use of a binary op name: treat as assign-like op with zero *)
                append_inst ctx ln
                  (Op { dst; op; a = v a; b = Some (Imm 0L); c = None; target_ty })
                  ln.text
            | [] ->
                trap_at Trap.Forbidden_syntax ~file ~lineno
                  ~msg:(Printf.sprintf "op '%s' needs operands" first_word) ())
     | _ ->
         (* plain assign: dst = value *)
         let src = value_of_text ctx rhs ~file ~lineno in
         append_inst ctx ln (Assign { dst; src }) ln.text)

let classify_direct ctx ln t =
  let file = ln.file and lineno = ln.lineno in
  let first_word =
    Util.first_word t
  in
  let rest_of kw =
    (* bounds tightened in place, single copy (sub+trim made two);
       kw is at the head by construction, panic( relies on the
       length offset landing on the paren *)
    Util.sub_trimmed t (String.length kw) (String.length t)
  in
  if Util.starts_with t "!" then begin
    let reg = Util.sub_trimmed t 1 (String.length t) in
    if not (Util.is_ident reg) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"release requires a register: !reg" ();
    append_inst ctx ln (Release reg) ln.text
  end
  else if Util.starts_with t "^" then begin
    let reg = Util.sub_trimmed t 1 (String.length t) in
    if not (Util.is_ident reg) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"move requires a register: ^reg" ();
    append_inst ctx ln (Move_inst reg) ln.text
  end
  else if first_word = "store" then begin
    let (base, offset, value, ty, move) =
      parse_store_like ctx (rest_of "store") ~kind:"store" ~file ~lineno
    in
    append_inst ctx ln (Store { base; offset; value; ty; move }) ln.text
  end
  else if first_word = "atomic_store" then begin
    let rest = rest_of "atomic_store" in
    let parts = Util.split_top_level rest ',' in
    if List.length parts < 2 then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"atomic_store requires base+off, value" ();
    let (base, offset) = parse_base_offset (String.trim (List.nth parts 0)) ~file ~lineno in
    let rest2 = String.concat ", " (Util.drop 1 parts) in
    let toks0 = Util.split_ws rest2 in
    let (toks1, ords) = split_ordering_suffix toks0 in
    let (vtoks, ty_opt) = split_as_type toks1 in
    let ty = Option.map (fun t -> parse_atomic_ty t ~file ~lineno) ty_opt in
    let (move, value) =
      parse_move_value ctx (String.concat " " vtoks) ~file ~lineno
    in
    let ordering =
      match ords with [ o ] -> (match parse_ordering o with Some x -> x | None -> Seq_cst) | _ -> Seq_cst
    in
    append_inst ctx ln (Atomic_store { base; offset; value; ordering; ty; move }) ln.text
  end
  else if first_word = "jmp" then begin
    let label = rest_of "jmp" in
    if not (Util.is_ident label) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"jmp requires a label" ();
    append_inst ctx ln (Jmp label) ln.text
  end
  else if first_word = "br_null" then begin
    let rest = rest_of "br_null" in
    match Util.split_once_outside_quotes rest '-' with
    | cond_text, Some arrow ->
        let arrow_rest = String.trim arrow in
        if not (Util.starts_with arrow_rest ">") then
          trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"br_null requires 'reg -> L_NULL, L_NOTNULL'" ();
        let labels_text = String.trim (String.sub arrow_rest 1 (String.length arrow_rest - 1)) in
        let labels = Util.split_top_level_trimmed labels_text ',' in
        (match labels with
         | [ a; b ] ->
             append_inst ctx ln
               (Br_null { reg = String.trim cond_text; null_label = a; notnull_label = b })
               ln.text
         | _ ->
             trap_at Trap.Forbidden_syntax ~file ~lineno
               ~msg:"br_null requires two labels" ());
    | _, None ->
        trap_at Trap.Forbidden_syntax ~file ~lineno
          ~msg:"br_null requires 'reg -> L_NULL, L_NOTNULL'" ();
  end
  else if first_word = "br" then begin
    let rest = rest_of "br" in
    match Util.split_once_outside_quotes rest '-' with
    | cond_text, Some arrow ->
        let arrow_rest = String.trim arrow in
        if not (Util.starts_with arrow_rest ">") then
          trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"br requires 'cond -> L1, L2'" ();
        let labels_text = String.trim (String.sub arrow_rest 1 (String.length arrow_rest - 1)) in
        let labels = Util.split_top_level_trimmed labels_text ',' in
        (match labels with
         | [ a; b ] ->
             append_inst ctx ln
               (Br { cond = String.trim cond_text; then_label = a; else_label = b })
               ln.text
         | _ ->
             trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"br requires two labels" ());
    | _, None ->
        trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"br requires 'cond -> L1, L2'" ();
  end
  else if first_word = "call" || first_word = "call_indirect" then begin
    let (fnv, args, carried) = parse_call_rhs ctx t ~file ~lineno in
    (match fnv with
     | Reg fname when first_word = "call" ->
         append_inst ctx ln (Call { dst = None; func = fname; args }) ln.text
     | other ->
         append_inst ctx ln
           (Call_indirect { dst = None; fn = other; args; carried_sig = carried })
           ln.text)
  end
  else if Util.starts_with t "?" then begin
    let src = Util.sub_trimmed t 1 (String.length t) in
    if not (Util.is_ident src) then
      trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"bare ? requires a register" ();
    append_inst ctx ln (Try_bare src) ln.text
  end
  else if first_word = "return" || first_word = "ret" then begin
    let rest = rest_of first_word in
    if rest = "" then append_inst ctx ln (Return None) ln.text
    else begin
      let tok =
        if Util.starts_with rest "^" then String.sub rest 1 (String.length rest - 1)
        else rest
      in
      append_inst ctx ln (Return (Some (value_of_text ctx tok ~file ~lineno))) ln.text
    end
  end
  else if first_word = "panic" || first_word = "panic_msg" ||
          Util.starts_with t "panic(" || Util.starts_with t "panic_msg(" then begin
    let is_msg = Util.starts_with t "panic_msg" in
    let rest = rest_of (if is_msg then "panic_msg" else "panic") in
    let inner =
      if Util.starts_with rest "(" && Util.ends_with rest ")" then
        String.sub rest 1 (String.length rest - 2)
      else rest
    in
    let parts = Util.split_top_level_trimmed inner ',' in
    let panic_code tok =
      match value_of_text ctx tok ~file ~lineno with
      | (Reg _ | Const_ref _ | Imm _ | Imm_u _) as v -> v
      | Float_lit _ | Text_lit _ ->
          trap_at Trap.Forbidden_syntax ~file ~lineno
            ~msg:"panic code must be an integer literal or register" ()
    in
    if not is_msg then begin
      let code =
        match parts with
        | [ c ] -> panic_code c
        | _ ->
            trap_at Trap.Forbidden_syntax ~file ~lineno
              ~msg:"panic requires one code argument" ()
      in
      append_inst ctx ln (Panic code) ln.text
    end
    else begin
      let (code, msg, len) =
        match parts with
        | [ c; m; l ] ->
            (panic_code c,
             Some (value_of_text ctx m ~file ~lineno),
             Some (value_of_text ctx l ~file ~lineno))
        | [ c ] -> (panic_code c, None, None)
        | _ ->
            trap_at Trap.Forbidden_syntax ~file ~lineno
              ~msg:"panic_msg requires (code, ptr, len)" ()
      in
      append_inst ctx ln (Panic_msg { code; msg; len }) ln.text
    end
  end
  else if first_word = "fence" then begin
    let rest = rest_of "fence" in
    let ordering =
      if rest = "" then None
      else parse_ordering (String.trim rest)
    in
    (match ordering with
     | None when rest <> "" ->
         trap_at Trap.Invalid_atomic_ordering ~file ~lineno
           ~msg:(Printf.sprintf "invalid fence ordering '%s'" rest) ();
     | _ -> append_inst ctx ln (Fence ordering) ln.text)
  end
  else if first_word = "transfer" then begin
    let rest = rest_of "transfer" in
    let parts = Util.split_top_level_trimmed rest ',' in
    (match parts with
     | [ c; v ] -> append_inst ctx ln (Transfer { container = c; value_reg = v }) ln.text
     | _ ->
         trap_at Trap.Forbidden_syntax ~file ~lineno
           ~msg:"transfer requires container, value" ());
  end
  else if first_word = "memcpy" || first_word = "memmove" then begin
    let rest = rest_of first_word in
    let parts = Util.split_top_level_trimmed rest ',' in
    (match parts with
     | [ d; s; n ] ->
         let body =
           if first_word = "memcpy" then
             Memcpy { dst = value_of_text ctx d ~file ~lineno; src = value_of_text ctx s ~file ~lineno; n = value_of_text ctx n ~file ~lineno }
           else
             Memmove { dst = value_of_text ctx d ~file ~lineno; src = value_of_text ctx s ~file ~lineno; n = value_of_text ctx n ~file ~lineno }
         in
         append_inst ctx ln body ln.text
     | _ ->
         trap_at Trap.Forbidden_syntax ~file ~lineno
           ~msg:(Printf.sprintf "%s requires dst, src, n" first_word) ());
  end
  else if first_word = "memset" then begin
    let rest = rest_of "memset" in
    let parts = Util.split_top_level_trimmed rest ',' in
    (match parts with
     | [ d; v; n ] ->
         append_inst ctx ln
           (Memset { dst = value_of_text ctx d ~file ~lineno; val_byte = value_of_text ctx v ~file ~lineno; n = value_of_text ctx n ~file ~lineno })
           ln.text
     | _ ->
         trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"memset requires dst, val, n" ());
  end
  else if first_word = "wipe" then begin
    let rest = rest_of "wipe" in
    let parts = Util.split_top_level_trimmed rest ',' in
    (match parts with
     | [ pv; nv ] ->
         append_inst ctx ln
           (Memset { dst = value_of_text ctx pv ~file ~lineno;
                     val_byte = Imm 0L;
                     n = value_of_text ctx nv ~file ~lineno })
           ln.text
     | _ ->
         trap_at Trap.Forbidden_syntax ~file ~lineno ~msg:"wipe requires ptr, len" ())
  end
  else if first_word = "lfence" || first_word = "verw" then
    append_inst ctx ln (Fence (Some Seq_cst)) ln.text
  else if first_word = "va_start" || first_word = "va_end" then begin
    let rest = rest_of first_word in
    let inner =
      if Util.starts_with rest "(" && Util.ends_with rest ")" then
        String.sub rest 1 (String.length rest - 2)
      else rest
    in
    let operands = Util.split_top_level_trimmed inner ',' in
    append_inst ctx ln (Va_op { what = first_word; operands }) ln.text
  end
  else if t = "early_return" then
    append_inst ctx ln Early_return ln.text
  else if first_word = "contract" then begin
    if not (contract_line_ok t) then
      trap_at Trap.Forbidden_syntax ~file ~lineno
        ~msg:(Printf.sprintf "malformed contract metadata line '%s'" t) ()
    (* registration metadata: no instruction *)
  end
  else if Util.starts_with t "#version" || Util.starts_with t "#npm_bind" then
    ()
  else if Util.starts_with t "@target-" then
    ()
  else
    trap_at Trap.Forbidden_syntax ~file ~lineno
      ~msg:(Printf.sprintf "unrecognized line '%s'" t)
      ~hint:"see docs/llm_cheat_sheet.md for the SA line forms" ()

(* Strict-shape slice fast path (compile perf): the common
   [dst = op a, b], [dst = a], [!r], [^r], [?r], [return v],
   [jmp L] and [br c -> A, B] lines parsed in place on the
   already comment-stripped/trimmed text, allocating only the
   strings the IR itself keeps.  Any deviation from the strict
   shape returns false before any trap or side effect and the
   caller falls back to the general path, so trap text/order and
   semantics are exactly the slow path's.  A token that could be
   a #def name (gate hit) also falls back, since fold_defs would
   rewrite it; with no defs the gate is all-clear. *)
(* Top-level helpers: intern_slice runs several times per
   classify_fast line, so no per-call ref/closure allocation. *)
let rec intern_hash_go t i b h =
  if i >= b then h
  else
    intern_hash_go t (i + 1) b
      ((h * 33) lxor Char.code (String.unsafe_get t i))

let rec intern_eq_go x t a len j =
  j >= len
  || (String.unsafe_get x j = String.unsafe_get t (a + j)
      && intern_eq_go x t a len (j + 1))

let rec intern_find t a len = function
  | [] -> None
  | x :: r ->
      if String.length x = len && intern_eq_go x t a len 0 then Some x
      else intern_find t a len r

let rec intern_rehash_list bigger mask = function
  | [] -> ()
  | y :: r ->
      let j =
        intern_hash_go y 0 (String.length y) 5381 land mask
      in
      bigger.(j) <- y :: bigger.(j);
      intern_rehash_list bigger mask r

let rec intern_rehash_go buckets bigger mask i =
  if i < Array.length buckets then begin
    intern_rehash_list bigger mask buckets.(i);
    intern_rehash_go buckets bigger mask (i + 1)
  end

let intern_slice ctx t a b =
  let len = b - a in
  let buckets = ctx.intern_buckets in
  let idx = intern_hash_go t a b 5381 land (Array.length buckets - 1) in
  match intern_find t a len buckets.(idx) with
  | Some x -> x
  | None ->
      let x = String.sub t a len in
      buckets.(idx) <- x :: buckets.(idx);
      ctx.intern_count <- ctx.intern_count + 1;
      if ctx.intern_count > 2 * Array.length buckets then begin
        let bigger = Array.make (2 * Array.length buckets) [] in
        intern_rehash_go buckets bigger (Array.length bigger - 1) 0;
        ctx.intern_buckets <- bigger
      end;
      x

(* Top-level classify_fast closure group: these ran as per-line
   closures capturing ctx/gate/t/n; lifted with explicit params so
   a classify_fast line allocates no closure for its scanners. *)
let cf_gate_hit gate t a b =
  match gate with
  | None -> false
  | Some g -> def_gate_hit g t a (b - a)

let cf_is_ws c = c = ' ' || c = '\t' || c = '\r'

let rec cf_skip_ws t n i =
  if i < n && cf_is_ws (String.unsafe_get t i) then cf_skip_ws t n (i + 1)
  else i

let rec cf_ident_end_go t n j =
  if j < n then
    let c = String.unsafe_get t j in
    if
      (c >= 'A' && c <= 'Z')
      || (c >= 'a' && c <= 'z')
      || c = '_' || (c >= '0' && c <= '9')
    then cf_ident_end_go t n (j + 1)
    else j
  else j

let cf_ident_end t n i =
  if i < n && Util.is_ident_start t.[i] then
    Some (cf_ident_end_go t n (i + 1))
  else None

let cf_is_mut_at t n i =
  i + 4 <= n && t.[i] = '&' && t.[i + 1] = 'm' && t.[i + 2] = 'u'
  && t.[i + 3] = 't' && (i + 4 = n || cf_is_ws t.[i + 4])

let cf_at_end t n i = cf_skip_ws t n i >= n

(* operand value at [i]: ident or integer literal; returns
   (value, next index).  Integer overflow/bad forms fall back. *)
let rec cf_operand_scan t n hex j digits =
  if j < n
     && (let c = t.[j] in
         c = '_' || (c >= '0' && c <= '9')
         || (hex
             && ((c >= 'a' && c <= 'f')
                 || (c >= 'A' && c <= 'F'))))
  then cf_operand_scan t n hex (j + 1)
         (if t.[j] = '_' then digits else digits + 1)
  else (j, digits)

let cf_operand ctx gate t n i =
  match cf_ident_end t n i with
  | Some j ->
      if cf_gate_hit gate t i j then None
      else
        let name = intern_slice ctx t i j in
        Some
          ( (if Hashtbl.length ctx.consts > 0
                && Hashtbl.mem ctx.consts name
             then Const_ref name
             else Reg name),
            j )
  | None ->
      let i0 =
        if i < n && (t.[i] = '-' || t.[i] = '+') then i + 1 else i
      in
      let hex =
        i0 + 1 < n && t.[i0] = '0'
        && (t.[i0 + 1] = 'x' || t.[i0 + 1] = 'X')
      in
      let (j, digits) =
        cf_operand_scan t n hex (if hex then i0 + 2 else i0) 0
      in
      if digits = 0 then None
      else if
        (* float literal: digits '.' digits [eE[+-]digits], or
           digits eE[+-]digits; strict form only, else fallback.
           Slow path: parse_value_atom float_of_string. *)
        (not hex)
        && j < n
        && (t.[j] = '.' || t.[j] = 'e' || t.[j] = 'E')
      then begin
        let k = ref j in
        let ok = ref true in
        if t.[!k] = '.' then begin
          incr k;
          let d0 = !k in
          while !k < n && t.[!k] >= '0' && t.[!k] <= '9' do incr k done;
          if !k = d0 then ok := false
        end;
        if !ok && !k < n && (t.[!k] = 'e' || t.[!k] = 'E') then begin
          incr k;
          if !k < n && (t.[!k] = '-' || t.[!k] = '+') then incr k;
          let d0 = !k in
          while !k < n && t.[!k] >= '0' && t.[!k] <= '9' do incr k done;
          if !k = d0 then ok := false
        end;
        if not !ok then None
        else
          match float_of_string_opt (String.sub t i (!k - i)) with
          | Some v -> Some (Float_lit v, !k)
          | None -> None
      end
      else
        match parse_int_slice_exact t i j with
        | Some v -> Some (Imm v, j)
        | None -> None

(* base[+off|-off] at [i]: (base, offset, next).  Strict form
   only; anything else falls back to parse_base_offset. *)
let rec cf_base_offset_scan t n hex d =
  if d < n
     && (let c = t.[d] in
         c = '_' || (c >= '0' && c <= '9')
         || (hex
             && ((c >= 'a' && c <= 'f')
                 || (c >= 'A' && c <= 'F'))))
  then cf_base_offset_scan t n hex (d + 1)
  else d

let cf_base_offset ctx gate t n i =
  match cf_ident_end t n i with
  | None -> None
  | Some j ->
      if cf_gate_hit gate t i j then None
      else
        let base = intern_slice ctx t i j in
        let k = cf_skip_ws t n j in
        if k < n && (t.[k] = '+' || t.[k] = '-') then begin
          let sign = if t.[k] = '-' then -1L else 1L in
          let d0 = cf_skip_ws t n (k + 1) in
          let hex =
            d0 + 1 < n && t.[d0] = '0'
            && (t.[d0 + 1] = 'x' || t.[d0 + 1] = 'X')
          in
          let d = cf_base_offset_scan t n hex (if hex then d0 + 2 else d0) in
          if d = d0 then None
          else
            match parse_int_slice_exact t d0 d with
            | Some v -> Some (base, Int64.mul sign v, d)
            | None -> None
        end
        else Some (base, 0L, j)

(* Primitive type by slice dispatch: the common [as u64] /
   [as ptr] suffix needs no intern + parse_ty (String.trim
   alloc + nominal scan + string match) per line.  Anything
   else (aliases, blob_handle, unknown names) falls back to
   intern + parse_ty, trap text/order unchanged. *)
let cf_prim_ty_slice t a b =
  let g i = String.unsafe_get t (a + i) in
  match b - a with
  | 2 -> (
      match (g 0, g 1) with
      | 'u', '8' -> Some U8
      | 'i', '8' -> Some I8
      | 'i', '1' -> Some I1
      | _ -> None)
  | 3 -> (
      match (g 0, g 1, g 2) with
      | 'u', '6', '4' -> Some U64
      | 'u', '3', '2' -> Some U32
      | 'u', '1', '6' -> Some U16
      | 'i', '6', '4' -> Some I64
      | 'i', '3', '2' -> Some I32
      | 'i', '1', '6' -> Some I16
      | 'f', '6', '4' -> Some F64
      | 'f', '3', '2' -> Some F32
      | 'p', 't', 'r' -> Some Ptr
      | _ -> None)
  | 4 -> (
      match (g 0, g 1, g 2, g 3) with
      | 'v', 'o', 'i', 'd' -> Some Void
      | 'v', '1', '2', '8' -> Some V128
      | 'b', 'o', 'o', 'l' -> Some I1
      | _ -> None)
  | 6
    when g 0 = 's' && g 1 = 't' && g 2 = 'r' && g 3 = 'i' && g 4 = 'n'
         && g 5 = 'g' ->
      Some Ptr
  | _ -> None

let cf_parse_ty_slice ctx ln t a b =
  match cf_prim_ty_slice t a b with
  | Some ty -> ty
  | None ->
      parse_ty (intern_slice ctx t a b) ~file:ln.file ~lineno:ln.lineno

(* trailing [as|to ty] at [j]: (prim_type option, ok).
   [validate]=false checks shape/gate only and does not
   intern or parse: the plain-assign caller discards the
   type name and the slow path does not validate it.
   [validate]=true parses (trapping on unknown names, as
   the callers' parse_ty did) via slice dispatch. *)
let cf_ty_suffix ~validate ctx gate ln t n j =
  let j = cf_skip_ws t n j in
  if j >= n then (None, true)
  else
    match cf_ident_end t n j with
    | Some k
      when k - j = 2
           && ((t.[j] = 'a' && t.[j + 1] = 's')
               || (t.[j] = 't' && t.[j + 1] = 'o'))
           && cf_skip_ws t n k > k ->
        let ts = cf_skip_ws t n k in
        (match cf_ident_end t n ts with
         | Some te when cf_at_end t n te && not (cf_gate_hit gate t ts te) ->
             ( (if validate then Some (cf_parse_ty_slice ctx ln t ts te)
                else None),
               true )
         | _ -> (None, false))
    | _ -> (None, false)

(* call argument list at [i] just past '(': strict operands with
   optional &/&mut/^/* cap prefix.  (args, next past ')') *)
let rec cf_call_args_loop ctx gate t n acc i =
  let i = cf_skip_ws t n i in
  if i < n && t.[i] = ')' then Some (List.rev acc, i + 1)
  else
    let (acap, i) =
      if cf_is_mut_at t n i
      then (Borrow, cf_skip_ws t n (i + 4))
      else if i < n && t.[i] = '&' then (Borrow, cf_skip_ws t n (i + 1))
      else if i < n && t.[i] = '^' then (Move, cf_skip_ws t n (i + 1))
      else if i < n && t.[i] = '*' then (Raw, cf_skip_ws t n (i + 1))
      else (By_value, i)
    in
    match cf_operand ctx gate t n i with
    | None -> None
    | Some (aval, j) ->
        let j = cf_skip_ws t n j in
        if j < n && t.[j] = ',' then
          cf_call_args_loop ctx gate t n ({ acap; aval } :: acc) (j + 1)
        else if j < n && t.[j] = ')' then
          Some (List.rev ({ acap; aval } :: acc), j + 1)
        else None

let cf_call_args ctx gate t n i = cf_call_args_loop ctx gate t n [] i

(* [@]callee(args) at [i]: (fname, args) when the whole rest of
   the line is consumed *)
let cf_callee_args ctx gate t n i =
  let i = if i < n && t.[i] = '@' then i + 1 else i in
  match cf_ident_end t n i with
  | Some j when not (cf_gate_hit gate t i j) ->
      let k = cf_skip_ws t n j in
      if k < n && t.[k] = '(' then
        (match cf_call_args ctx gate t n (k + 1) with
         | Some (args, e) when cf_at_end t n e ->
             Some (intern_slice ctx t i j, args)
         | _ -> None)
      else None
  | _ -> None

let rec cf_word_eq t a b w j =
  j >= b - a
  || (String.unsafe_get t (a + j) = String.unsafe_get w j
      && cf_word_eq t a b w (j + 1))

let cf_word_is t a b w =
  b - a = String.length w && cf_word_eq t a b w 0

(* op operands: v (, v)* *)
let rec cf_operands ctx gate t n acc i =
  match cf_operand ctx gate t n i with
  | None -> None
  | Some (v, j) ->
      let j = cf_skip_ws t n j in
      if j < n && t.[j] = ',' then
        cf_operands ctx gate t n (v :: acc) (cf_skip_ws t n (j + 1))
      else Some (List.rev (v :: acc), j)

let cf_borrow ctx gate ln t n dst mut j =
  match cf_ident_end t n j with
  | Some e when cf_at_end t n e && not (cf_gate_hit gate t j e) ->
      append_inst ctx ln
        (Borrow { dst; src = intern_slice ctx t j e; mut }) t;
      true
  | _ -> false

(* plain assign value: operand [as|to ty] at end.  Slow path
   parse_value strips the cast suffix and ignores the type name
   (no validation); gate-hit on the type token falls back so
   fold_defs semantics are preserved.  This is the dominant
   miss shape in generated SA (dst = 0 as u64). *)
let cf_assign_value ctx gate ln t n dst i =
  match cf_operand ctx gate t n i with
  | Some (v, j) ->
      let (_ty_opt, ok) =
        cf_ty_suffix ~validate:false ctx gate ln t n j
      in
      if ok then begin
        append_inst ctx ln (Assign { dst; src = v }) t;
        true
      end
      else false
  | None -> false

(* Parse in place over t[a..b): the trimmed bounds of ln.text,
   so the common generated line needs no trim copy.  raw_text
   is ln.text, matching the slow path. *)
let classify_fast ctx ln t a b =
  let n = b in
  let gate =
    if Hashtbl.length ctx.defs = 0 then None else Some (def_gate ctx)
  in
  if a >= b then false
  else if t.[a] = '!' || t.[a] = '^' || t.[a] = '?' then begin
    let i = cf_skip_ws t n (a + 1) in
    match cf_ident_end t n i with
    | Some j when cf_at_end t n j && not (cf_gate_hit gate t i j) ->
        let reg = intern_slice ctx t i j in
        append_inst ctx ln
          (if t.[a] = '!' then Release reg
           else if t.[a] = '^' then Move_inst reg
           else Try_bare reg)
          t;
        true
    | _ -> false
  end
  else
    match cf_ident_end t n a with
    | None -> false
    | Some w1_end ->
        let i = cf_skip_ws t n w1_end in
        if i < n && t.[i] = '=' && not (cf_gate_hit gate t a w1_end) then begin
          (* assignment: dst = ... *)
          let dst = intern_slice ctx t a w1_end in
          let rhs = cf_skip_ws t n (i + 1) in
          match cf_ident_end t n rhs with
          | Some op_end ->
              let after_op = cf_skip_ws t n op_end in
              let op_name = intern_slice ctx t rhs op_end in
              (match parse_op_kind op_name with
               | Some op
                 when after_op > op_end && after_op < n
                      && not (cf_gate_hit gate t rhs op_end) ->
                   (* operands: v (, v)* [as|to ty] *)
                   (match cf_operands ctx gate t n [] after_op with
                    | None -> false
                    | Some (args, j) ->
                        let (ty_opt, ok) =
                          if cf_at_end t n j then (None, true)
                          else
                            match cf_ident_end t n j with
                            | Some k
                              when (cf_word_is t j k "as" || cf_word_is t j k "to")
                                   && cf_skip_ws t n k > k ->
                                let ty_start = cf_skip_ws t n k in
                                (match cf_ident_end t n ty_start with
                                 | Some ty_end
                                   when cf_at_end t n ty_end
                                        && not (cf_gate_hit gate t ty_start ty_end) ->
                                     (Some (ty_start, ty_end), true)
                                 | _ -> (None, false))
                            | _ -> (None, false)
                        in
                        if not ok then false
                        else
                          let arity_ok =
                            if op_is_unary op then List.length args = 1
                            else if op_is_ternary op then
                              List.length args = 3
                            else
                              List.length args = 1 || List.length args = 2
                          in
                          if not arity_ok then false
                          else begin
                            (* target_ty parses before operands in
                               the slow path; operands here cannot
                               trap, so order is unobservable *)
                            let target_ty =
                              match ty_opt with
                              | Some (ty_start, ty_end) ->
                                  Some
                                    (cf_parse_ty_slice ctx ln t ty_start
                                       ty_end)
                              | None -> None
                            in
                            let (a, b, c) =
                              match args with
                              | [ a ] ->
                                  if op_is_unary op then (a, None, None)
                                  else (a, Some (Imm 0L), None)
                              | [ a; b ] -> (a, Some b, None)
                              | [ a; b; c ] -> (a, Some b, Some c)
                              | _ -> assert false
                            in
                            append_inst ctx ln
                              (Op { dst; op; a; b; c; target_ty })
                              t;
                            true
                          end)
               | Some _ -> false
               | None when cf_gate_hit gate t rhs op_end -> false
               | None ->
                   (* strict special forms; any deviation is false
                      and the general path re-parses from scratch *)
                   let arg = cf_skip_ws t n op_end in
                   (match op_name with
                    | "alloc" | "alloc_nozero" | "arena_alloc" | "arena_alloc_nozero" | "stack_alloc" ->
                        (match cf_operand ctx gate t n arg with
                         | Some (size, j) when cf_at_end t n j ->
                             append_inst ctx ln
                               (Alloc
                                  { dst; size;
                                    stack = op_name = "stack_alloc";
                                    arena = op_name = "arena_alloc" || op_name = "arena_alloc_nozero";
                                    nozero = op_name = "alloc_nozero" || op_name = "arena_alloc_nozero" })
                               t;
                             true
                         | _ -> false)
                    | "load" | "take" ->
                        (match cf_base_offset ctx gate t n arg with
                         | Some (base, offset, j) ->
                             let (ty_opt, ok) =
                               cf_ty_suffix ~validate:true ctx gate ln t n j
                             in
                             if not ok then false
                             else begin
                               let ty =
                                 match ty_opt with
                                 | Some ty -> ty
                                 | None -> I64
                               in
                               append_inst ctx ln
                                 (Load
                                    { dst; base; offset; ty;
                                      is_take = op_name = "take" })
                                 t;
                               true
                             end
                         | None -> false)
                    | "ptr_add" ->
                        (match cf_ident_end t n arg with
                         | Some j when not (cf_gate_hit gate t arg j) ->
                             let k = cf_skip_ws t n j in
                             if k < n && t.[k] = ',' then
                               (match cf_operand ctx gate t n (cf_skip_ws t n (k + 1)) with
                                | Some (off, e) when cf_at_end t n e ->
                                    append_inst ctx ln
                                      (Ptr_add
                                         { dst;
                                           base =
                                             intern_slice ctx t arg j;
                                           off })
                                      t;
                                    true
                                | _ -> false)
                             else false
                         | _ -> false)
                    | "call" ->
                        (match cf_callee_args ctx gate t n arg with
                         | Some (func, args) ->
                             append_inst ctx ln
                               (Call { dst = Some dst; func; args }) t;
                             true
                         | None -> false)
                    | "rdtsc" ->
                        if cf_at_end t n arg then begin
                          append_inst ctx ln (Rdtsc dst) t;
                          true
                        end
                        else false
                    | "assume_safe" ->
                        (match cf_ident_end t n arg with
                         | Some j
                           when cf_at_end t n j && not (cf_gate_hit gate t arg j) ->
                             append_inst ctx ln
                               (Assume_safe
                                  { dst;
                                    src = intern_slice ctx t arg j })
                               t;
                             true
                         | _ -> false)
                    | "call_indirect" | "atomic_load" | "cmpxchg"
                    | "assume_borrow" | "va_arg" -> false
                    | _ when Util.starts_with op_name "atomic_rmw_" ->
                        false
                    | _ ->
                        (* plain assign dst = operand [as ty] *)
                        cf_assign_value ctx gate ln t n dst rhs))
          | None ->
              if cf_is_mut_at t n rhs
              then cf_borrow ctx gate ln t n dst true (cf_skip_ws t n (rhs + 4))
              else if rhs < n && t.[rhs] = '&'
                      && not (rhs + 1 < n && t.[rhs + 1] = '@')
              then cf_borrow ctx gate ln t n dst false (cf_skip_ws t n (rhs + 1))
              else if rhs < n && t.[rhs] = '*' then
                (match cf_ident_end t n (cf_skip_ws t n (rhs + 1)) with
                 | Some e
                   when cf_at_end t n e
                        && not (cf_gate_hit gate t (cf_skip_ws t n (rhs + 1)) e) ->
                     append_inst ctx ln
                       (Raw_cast
                          { dst;
                            src =
                              intern_slice ctx t (cf_skip_ws t n (rhs + 1)) e })
                       t;
                     true
                 | _ -> false)
              else if rhs < n && t.[rhs] = '^' then
                (match cf_operand ctx gate t n (cf_skip_ws t n (rhs + 1)) with
                 | Some (v, j) when cf_at_end t n j ->
                     append_inst ctx ln (Assign { dst; src = v }) t;
                     true
                 | _ -> false)
              else if rhs < n && t.[rhs] = '?' then
                (match cf_ident_end t n (cf_skip_ws t n (rhs + 1)) with
                 | Some e
                   when cf_at_end t n e
                        && not (cf_gate_hit gate t (cf_skip_ws t n (rhs + 1)) e) ->
                     append_inst ctx ln
                       (Try_op
                          { dst;
                            src =
                              intern_slice ctx t (cf_skip_ws t n (rhs + 1)) e })
                       t;
                     true
                 | _ -> false)
              else cf_assign_value ctx gate ln t n dst rhs
        end
        else if
          (cf_word_is t a w1_end "panic"
           || cf_word_is t a w1_end "panic_msg")
          && not (cf_gate_hit gate t a w1_end)
        then begin
          (* panic(code) / panic code / panic_msg(code,msg,len);
             strict operands only, else slow classify_direct *)
          let is_msg = w1_end = 9 in
          let arg =
            if i < n && t.[i] = '(' then cf_skip_ws t n (i + 1) else i
          in
          let paren = i < n && t.[i] = '(' in
          let code_ok = function
            | Reg _ | Const_ref _ | Imm _ | Imm_u _ -> true
            | _ -> false
          in
          match cf_operand ctx gate t n arg with
          | Some (code, j) when code_ok code ->
              let j = cf_skip_ws t n j in
              if not is_msg then
                if paren && j < n && t.[j] = ')' && cf_at_end t n (j + 1)
                then begin
                  append_inst ctx ln (Panic code) t; true
                end
                else if (not paren) && cf_at_end t n j then begin
                  append_inst ctx ln (Panic code) t; true
                end
                else false
              else if paren && j < n && t.[j] = ',' then
                (match cf_operand ctx gate t n (cf_skip_ws t n (j + 1)) with
                 | Some (msg, j2) ->
                     let j2 = cf_skip_ws t n j2 in
                     if j2 < n && t.[j2] = ',' then
                       (match
                          cf_operand ctx gate t n (cf_skip_ws t n (j2 + 1))
                        with
                        | Some (len, j3) ->
                            let j3 = cf_skip_ws t n j3 in
                            if j3 < n && t.[j3] = ')'
                               && cf_at_end t n (j3 + 1)
                            then begin
                              append_inst ctx ln
                                (Panic_msg
                                   { code; msg = Some msg; len = Some len })
                                t;
                              true
                            end
                            else false
                        | None -> false)
                     else false
                 | None -> false)
              else if paren && j < n && t.[j] = ')' && cf_at_end t n (j + 1)
              then begin
                append_inst ctx ln
                  (Panic_msg { code; msg = None; len = None }) t;
                true
              end
              else false
          | _ -> false
        end
        else if
          (cf_word_is t a w1_end "memcpy"
           || cf_word_is t a w1_end "memmove"
           || cf_word_is t a w1_end "memset")
          && not (cf_gate_hit gate t a w1_end)
        then begin
          (* memcpy/memmove/memset dst, src/val, n: strict operands *)
          match cf_operands ctx gate t n [] i with
          | Some ([ x; y; z ], j) when cf_at_end t n j ->
              append_inst ctx ln
                (if cf_word_is t a w1_end "memcpy" then
                   Memcpy { dst = x; src = y; n = z }
                 else if cf_word_is t a w1_end "memmove" then
                   Memmove { dst = x; src = y; n = z }
                 else Memset { dst = x; val_byte = y; n = z })
                t;
              true
          | _ -> false
        end
        else if cf_word_is t a w1_end "store" && not (cf_gate_hit gate t a w1_end)
        then begin
          match cf_base_offset ctx gate t n i with
          | Some (base, offset, j) ->
              let k = cf_skip_ws t n j in
              if k < n && t.[k] = ',' then begin
                let v0 = cf_skip_ws t n (k + 1) in
                let (move, vres) =
                  if v0 < n && t.[v0] = '^' then
                    ( true,
                      match cf_ident_end t n (cf_skip_ws t n (v0 + 1)) with
                      | Some e when not (cf_gate_hit gate t (cf_skip_ws t n (v0 + 1)) e) ->
                          Some
                            ( Reg
                                (intern_slice ctx t (cf_skip_ws t n (v0 + 1)) e),
                              e )
                      | _ -> None )
                  else (false, cf_operand ctx gate t n v0)
                in
                match vres with
                | Some (value, e) ->
                    let (ty, ok) = cf_ty_suffix ~validate:true ctx gate ln t n e in
                    if not ok then false
                    else begin
                      append_inst ctx ln
                        (Store { base; offset; value; ty; move }) t;
                      true
                    end
                | None -> false
              end
              else false
          | None -> false
        end
        else if cf_word_is t a w1_end "call" && not (cf_gate_hit gate t a w1_end)
        then begin
          match cf_callee_args ctx gate t n i with
          | Some (func, args) ->
              append_inst ctx ln
                (Call { dst = None; func; args }) t;
              true
          | None -> false
        end
        else if cf_word_is t a w1_end "return" || cf_word_is t a w1_end "ret" then begin
          if i >= n then begin
            append_inst ctx ln (Return None) t;
            true
          end
          else
            match cf_operand ctx gate t n i with
            | Some (v, j) when cf_at_end t n j ->
                append_inst ctx ln (Return (Some v)) t;
                true
            | _ -> false
        end
        else if cf_word_is t a w1_end "jmp" then begin
          match cf_ident_end t n i with
          | Some j when cf_at_end t n j && not (cf_gate_hit gate t i j) ->
              append_inst ctx ln (Jmp (intern_slice ctx t i j)) t;
              true
          | _ -> false
        end
        else if cf_word_is t a w1_end "br" then begin
          match cf_ident_end t n i with
          | Some cond_end when not (cf_gate_hit gate t i cond_end) ->
              let j = cf_skip_ws t n cond_end in
              if j + 1 < n && t.[j] = '-' && t.[j + 1] = '>' then begin
                let a_start = cf_skip_ws t n (j + 2) in
                match cf_ident_end t n a_start with
                | Some a_end when not (cf_gate_hit gate t a_start a_end) ->
                    let k = cf_skip_ws t n a_end in
                    if k < n && t.[k] = ',' then begin
                      let b_start = cf_skip_ws t n (k + 1) in
                      match cf_ident_end t n b_start with
                      | Some b_end
                        when cf_at_end t n b_end && not (cf_gate_hit gate t b_start b_end) ->
                          append_inst ctx ln
                            (Br
                               { cond = intern_slice ctx t i cond_end;
                                 then_label =
                                   intern_slice ctx t a_start a_end;
                                 else_label =
                                   intern_slice ctx t b_start b_end })
                            t;
                          true
                      | _ -> false
                    end
                    else false
                | _ -> false
              end
              else false
          | _ -> false
        end
        else false

let rec classify_line ctx ln =
  let (fa, fb) = Util.strip_comment_trim_bounds ln.text in
  let fast_done =
    fa < fb
    && (Util.is_ident_start ln.text.[fa]
        || ln.text.[fa] = '!' || ln.text.[fa] = '^'
        || ln.text.[fa] = '?')
    && classify_fast ctx ln ln.text fa fb
  in
  if fast_done then begin
    if ctx.expand_prof then ctx.fast_hit <- ctx.fast_hit + 1
  end
  else
  let t =
    if fa = 0 && fb = String.length ln.text then ln.text
    else String.sub ln.text fa (fb - fa)
  in
  if t = "" then ()
  else if t.[0] = '#' && Util.starts_with t "#loc" then begin
    let rest = String.trim (String.sub t 4 (String.length t - 4)) in
    (* form: "file":line:col *)
    let rec find_colon i in_q esc =
      if i >= String.length rest then None
      else if esc then find_colon (i + 1) in_q false
      else if rest.[i] = '\\' && in_q then find_colon (i + 1) in_q true
      else if rest.[i] = '"' then find_colon (i + 1) (not in_q) false
      else if rest.[i] = ':' && not in_q then Some i
      else find_colon (i + 1) in_q false
    in
    (match find_colon 0 false false with
     | None ->
         trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
           ~msg:"#loc requires \"file\":line:col" ();
     | Some c1 ->
         let file_part = String.trim (String.sub rest 0 c1) in
         let rest2 = String.trim (String.sub rest (c1 + 1) (String.length rest - c1 - 1)) in
         (match Util.split_once_outside_quotes rest2 ':' with
          | (ls, Some cs) ->
              let fname =
                if String.length file_part >= 2 && file_part.[0] = '"' then
                  decode_string_literal ~file:ln.file ~lineno:ln.lineno file_part
                else file_part
              in
              let uline = try int_of_string (String.trim ls) with _ -> 0 in
              let ucol = try int_of_string (String.trim cs) with _ -> 0 in
              ctx.pending_upstream <- Some { ufile = fname; uline; ucol }
          | _ ->
              trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                ~msg:"#loc requires \"file\":line:col" ()));
  end
  else if t.[0] = '@' && starts_word t "@const" then begin
    let rest = String.trim (String.sub t 6 (String.length t - 6)) in
    match Util.split_once_outside_quotes rest '=' with
    | _, None ->
        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
          ~msg:"@const requires NAME = literal" ();
    | (nm, Some lit) ->
        let nm = String.trim nm in
        let lit = String.trim lit in
        if not (Util.is_ident nm) then
          trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
            ~msg:(Printf.sprintf "invalid @const name '%s'" nm) ();
        let duplicate_const = Hashtbl.mem ctx.consts nm in
        let decode_hex_literal lit =
          let inner = String.trim (String.sub lit 4 (String.length lit - 4)) in
          if Util.starts_with inner "\"" then
            decode_string_literal ~file:ln.file ~lineno:ln.lineno inner
          else
            decode_escape_bytes ~file:ln.file ~lineno:ln.lineno inner
        in
        let repeat_info = ref None in
        let (ckind, bytes, vtable_slots) =
          if Util.starts_with lit "utf8:" then begin
            (Utf8, decode_string_literal ~file:ln.file ~lineno:ln.lineno
              (String.trim (String.sub lit 5 (String.length lit - 5))), [])
          end
          else if Util.starts_with lit "hex:" then begin
            (Hex, decode_hex_literal lit, [])
          end
          else if Util.starts_with lit "repeat:" then begin
            let body = String.trim (String.sub lit 7 (String.length lit - 7)) in
            match Util.split_once_outside_quotes body ' ' with
            | _, None ->
                trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                  ~msg:"repeat literal requires <count> of <byte>" ()
            | (count_text, Some rest) ->
                let rest = String.trim rest in
                if not (Util.starts_with rest "of ") && not (Util.starts_with rest "of\t") then
                  trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                    ~msg:"repeat literal requires <count> of <byte>" ();
                let byte_text =
                  String.trim (String.sub rest 3 (String.length rest - 3))
                in
                let count =
                  match parse_int_token (String.trim count_text) with
                  | Some v -> Int64.to_int v
                  | None ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:"bad repeat count" ()
                in
                let byte =
                  if Util.starts_with byte_text "0x" then begin
                    (try int_of_string byte_text
                     with _ ->
                       trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                         ~msg:"bad repeat byte" ())
                  end
                  else if Util.starts_with byte_text "\\x" then begin
                    let hex = String.sub byte_text 2 (String.length byte_text - 2) in
                    (try int_of_string ("0x" ^ hex)
                     with _ ->
                       trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                         ~msg:"bad repeat byte" ())
                  end
                  else if String.length byte_text = 3 && byte_text.[0] = '\'' && byte_text.[2] = '\'' then
                    Char.code byte_text.[1]
                  else
                    (match parse_int_token byte_text with
                     | Some v -> Int64.to_int v
                     | None ->
                         trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                           ~msg:"bad repeat byte" ())
                in
                repeat_info := Some (count, byte);
                (Repeat, "", [])
          end
          else if Util.starts_with lit "vtable" then begin
            let open_brace =
              match String.index_opt lit '{' with
              | Some i -> i
              | None ->
                  trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                    ~msg:"vtable literal requires { slot = @fn, ... }" ()
            in
            let close_brace =
              match String.rindex_opt lit '}' with
              | Some i -> i
              | None ->
                  trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                    ~msg:"unterminated vtable literal" ()
            in
            let inner =
              String.sub lit (open_brace + 1) (close_brace - open_brace - 1)
            in
            let slots =
              Util.filter_map
                (fun part ->
                   let part = String.trim part in
                   if part = "" then None
                   else
                     (match Util.split_once_outside_quotes part '=' with
                      | (sname, Some ftext) ->
                          let sname = String.trim sname in
                          let ftext = String.trim ftext in
                          let fname =
                            if Util.starts_with ftext "@" then
                              String.sub ftext 1 (String.length ftext - 1)
                            else ftext
                          in
                          Some (sname, fname)
                      | _ ->
                          trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                            ~msg:"vtable slot requires name = @function" ()))
                (Util.split_top_level inner ',')
            in
            (VTable, "", slots)
          end
          else if Util.starts_with lit "struct" then begin
            let open_brace =
              match String.index_opt lit '{' with
              | Some i -> i
              | None ->
                  trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                    ~msg:"struct literal requires { name: size = literal, ... }" ()
            in
            let close_brace =
              match String.rindex_opt lit '}' with
              | Some i -> i
              | None ->
                  trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                    ~msg:"unterminated struct literal" ()
            in
            let inner =
              String.sub lit (open_brace + 1) (close_brace - open_brace - 1)
            in
            let ob = Buffer.create 64 in
            List.iter
              (fun part ->
                 let part = String.trim part in
                 if part <> "" then begin
                   (* name: size = literal *)
                   let (lhs, lit_text) =
                     match Util.split_once_outside_quotes part '=' with
                     | (l, Some rhs) -> (String.trim l, String.trim rhs)
                     | _ ->
                         trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                           ~msg:"struct field requires name: size = literal" ()
                   in
                   let size =
                     match Util.split_once_outside_quotes lhs ':' with
                     | (_, Some sz) ->
                         (match parse_int_token (String.trim sz) with
                          | Some v -> Int64.to_int v
                          | None ->
                              trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                                ~msg:"bad struct field size" ())
                     | _ ->
                         trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                           ~msg:"struct field requires name: size" ()
                   in
                   let field_bytes =
                     if Util.starts_with lit_text "hex:" then
                       decode_hex_literal lit_text
                     else if Util.starts_with lit_text "utf8:" then
                       decode_string_literal ~file:ln.file ~lineno:ln.lineno
                         (String.trim (String.sub lit_text 5 (String.length lit_text - 5)))
                     else
                       trap_at Trap.Unsupported_type ~file:ln.file ~lineno:ln.lineno
                         ~msg:(Printf.sprintf "unsupported struct field literal '%s'" lit_text) ()
                   in
                   if String.length field_bytes <> size then
                     trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                       ~msg:"struct field value length does not match declared size" ();
                   let cur = Buffer.length ob in
                   Buffer.add_string ob field_bytes;
                   for _ = Buffer.length ob to cur + size - 1 do
                     Buffer.add_char ob '\000'
                   done;
                   if Buffer.length ob > cur + size then begin
                     (* truncate overshoot: rebuild *)
                     let contents = Buffer.contents ob in
                     Buffer.clear ob;
                     Buffer.add_substring ob contents 0 (cur + size)
                   end
                 end)
              (Util.split_top_level inner ',');
            (Struct_, Buffer.contents ob, [])
          end
          else
            trap_at Trap.Unsupported_type ~file:ln.file ~lineno:ln.lineno
              ~msg:(Printf.sprintf "unsupported @const literal '%s' (utf8:/hex:/vtable/struct supported)" lit) ()
        in
        let (rep_count, rep_byte) =
          match !repeat_info with
          | Some (c, b) -> (Some c, Some b)
          | None -> (None, None)
        in
        let decl =
          { cname = nm; literal_text = lit; ckind; cbytes = bytes;
            crepeat_count = rep_count; crepeat_byte = rep_byte;
            vtable_slots;
            const_source_line = ln.lineno;
            const_expanded_line = ctx.expanded_counter + 1 }
        in
        if duplicate_const then begin
          match Hashtbl.find_opt ctx.consts nm with
          | Some old
            when old.ckind = decl.ckind && old.cbytes = decl.cbytes &&
                 old.vtable_slots = decl.vtable_slots -> ()
          | _ ->
              trap_at Trap.Duplicate_def ~file:ln.file ~lineno:ln.lineno
                ~msg:(Printf.sprintf "duplicate @const '%s'" nm) ()
        end
        else begin
          Hashtbl.replace ctx.consts nm decl;
          ctx.consts_rev <- decl :: ctx.consts_rev;
          ctx.const_count <- ctx.const_count + 1
        end;
        ctx.expanded_counter <- ctx.expanded_counter + 1
  end
  else if t.[0] = '#' && starts_word t "#def" then
    register_def ctx ln t
  else if t.[0] = '@' && header_kind_of_prefix t <> None then begin
    (* entry is the index the next instruction will occupy *)
    let next_idx = ctx.inst_count in
    let fsig = parse_header ctx ln ~entry:next_idx in
    (* duplicate declarations: @externs may be redeclared (including
       target-conditional variants) and an @extern may later be
       satisfied by a definition; two bodies for one name trap *)
    (match Hashtbl.find_opt ctx.sig_tbl fsig.fname with
     | None ->
         Hashtbl.replace ctx.sig_tbl fsig.fname fsig;
         ctx.sigs_rev <- fsig.fname :: ctx.sigs_rev
     | Some old ->
         let bodiless k = k = External || k = Exported_decl in
         if bodiless old.fkind && not (bodiless fsig.fkind) then
           Hashtbl.replace ctx.sig_tbl fsig.fname fsig
         else if old.fkind = External && fsig.fkind = Exported_decl then
           (* cross-unit marker is stronger than a bare @extern *)
           Hashtbl.replace ctx.sig_tbl fsig.fname fsig
         else if bodiless fsig.fkind || bodiless old.fkind then
           () (* keep the first declaration *)
         else
           trap_at Trap.Duplicate_def ~file:ln.file ~lineno:ln.lineno
             ~msg:(Printf.sprintf "duplicate function definition '%s'" fsig.fname) ())
  end
  else if is_label_line t then begin
    let label = intern_slice ctx t 0 (String.length t - 1) in
    append_inst ctx ln (Label label) ln.text
  end
  else if Util.starts_with t "$" then begin
    if not (Util.ends_with t "$" && String.length t >= 2) then
      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
        ~msg:"unterminated native escape ($ ... $)" ();
    let inner = String.sub t 1 (String.length t - 2) in
    append_inst ctx ln (Native (String.trim inner)) ln.text
  end
  else if starts_word t "assume_cap" || starts_word t "assert_cap"
          || starts_word t "assume_pred" || starts_word t "assert_pred"
          || Util.starts_with t "handle fails="
          || starts_word t "contract" then begin
    let words =
      String.split_on_char ' ' (String.trim t)
      |> List.map String.trim |> List.filter (fun w -> w <> "")
    in
    let pred_op op =
      List.mem op [ "lt"; "le"; "gt"; "ge"; "eq"; "ne" ]
    in
    let pred_bound w =
      match parse_int_token w with
      | Some v -> Imm v
      | None when Util.is_ident w -> Reg w
      | None ->
          trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
            ~msg:"predicate bound must be an integer or a register" ()
    in
    (match words with
     | [ "assume_cap"; cap; "from"; source ] ->
         append_inst ctx ln (Assume_cap { cap; source }) ln.text
     | [ "assert_cap"; cap ] ->
         append_inst ctx ln (Assert_cap { cap }) ln.text
     | [ "contract"; id; kind; "line"; n ]
       when Util.is_ident id
            && List.mem kind [ "cap_fs"; "cap_net"; "pred"; "fails" ] ->
         (match parse_int_token n with
          | Some v when v > 0L && v <= 100000000L ->
              append_inst ctx ln
                (Register_contract
                   { id; kind; line = Int64.to_int v })
                ln.text
          | _ ->
              trap_at Trap.Forbidden_syntax ~file:ln.file
                ~lineno:ln.lineno
                ~msg:"contract <id> <cap_fs|cap_net|pred|fails> line <n>" ())
     | [ "assume_pred"; reg; op; bound; "from"; source ]
       when Util.is_ident reg && pred_op op ->
         append_inst ctx ln
           (Assume_pred { reg; op; bound = pred_bound bound; source })
           ln.text
     | [ "assert_pred"; reg; op; bound ]
       when Util.is_ident reg && pred_op op ->
         append_inst ctx ln
           (Assert_pred { reg; op; bound = pred_bound bound }) ln.text
     | [ "handle"; spec; "from"; source ]
       when Util.starts_with spec "fails=" ->
         let mask =
           parse_fails_list
             (String.sub spec 6 (String.length spec - 6))
             ~file:ln.file ~lineno:ln.lineno
         in
         append_inst ctx ln (Handle_fails { mask; source }) ln.text
     | _ ->
         trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
           ~msg:"assume_cap/assert_cap/assume_pred/assert_pred/handle/contract form" ())
  end
  else begin
    if ctx.expand_prof then begin
      ctx.fast_miss <- ctx.fast_miss + 1;
      (* head word: rhs head for assignments, else first word *)
      let n = String.length t in
      let eq = try String.index t '=' with Not_found -> -1 in
      let i = ref (if eq >= 0 then eq + 1 else 0) in
      while !i < n && (t.[!i] = ' ' || t.[!i] = '\t') do incr i done;
      let j = ref !i in
      while !j < n && Util.is_ident_char t.[!j] do incr j done;
      let head =
        if !j > !i then String.sub t !i (!j - !i)
        else if !i < n then String.make 1 t.[!i] else "?"
      in
      let c = try Hashtbl.find ctx.fast_miss_shapes head with Not_found -> 0 in
      Hashtbl.replace ctx.fast_miss_shapes head (c + 1)
    end;
    let folded = fold_defs ctx t in
    let folded_ln = { ln with text = folded } in
    match find_assignment folded with
    | Some (lhs, rhs) -> classify_assignment ctx folded_ln lhs rhs
    | None -> classify_direct ctx folded_ln folded
  end

and find_assignment t =
  let n = String.length t in
  let in_q = ref false and esc = ref false and depth = ref 0 in
  let rec go i =
    if i >= n then None
    else
      let c = t.[i] in
      if !esc then begin esc := false; go (i + 1) end
      else if c = '\\' && !in_q then begin esc := true; go (i + 1) end
      else if c = '"' then begin in_q := not !in_q; go (i + 1) end
      else if not !in_q && c = '(' then begin incr depth; go (i + 1) end
      else if not !in_q && c = ')' then begin decr depth; go (i + 1) end
      else if not !in_q && !depth = 0 && c = '=' then begin
        (* trimmed bounds, one substring each instead of sub+trim *)
        let trim_sub a b =
          let a = ref a and b = ref b in
          while !a < !b && (t.[!a] = ' ' || t.[!a] = '\t' || t.[!a] = '\r' || t.[!a] = '\n' || t.[!a] = '\012') do
            incr a
          done;
          while !b > !a
                && (t.[!b - 1] = ' ' || t.[!b - 1] = '\t' || t.[!b - 1] = '\r' || t.[!b - 1] = '\n' || t.[!b - 1] = '\012')
          do
            decr b
          done;
          String.sub t !a (!b - !a)
        in
        let lhs = trim_sub 0 i in
        let rhs = trim_sub (i + 1) n in
        if lhs <> "" && rhs <> "" &&
           (Util.is_ident lhs ||
            (match Util.split_on_char ',' lhs with
             | [ a; b ] -> Util.is_ident (String.trim a) && Util.is_ident (String.trim b)
             | _ -> false))
        then Some (lhs, rhs)
        else None
      end
      else go (i + 1)
  in
  go 0

(* ---------------- macro expansion emission ---------------- *)

(* Macro parameter substitution.  Longest parameter-name prefix
   wins: [%name_SIZE] with param [name] substitutes the prefix,
   leaving [_SIZE].  The old form scanned every parameter name
   (sorted by length) at each [%], quadratic in parameter count
   for wide macros; instead build a hash table once per expansion
   and probe prefix lengths from longest to shortest, which is
   the same longest-match semantics for any parameter names. *)
let subst_table map =
  let tbl = Hashtbl.create (max 16 (List.length map * 2)) in
  let maxlen = ref 0 in
  List.iter
    (fun (pname, v) ->
       if not (Hashtbl.mem tbl pname) then Hashtbl.replace tbl pname v;
       if String.length pname > !maxlen then
         maxlen := String.length pname)
    map;
  (tbl, !maxlen)

let subst_params_tbl text (tbl, maxlen) =
  let n = String.length text in
  (* Lazy buffer: most body lines contain no [%param] at all, and
     a [%] that matches no parameter is copied verbatim, so when
     nothing substitutes the input string is returned as-is with
     zero allocation.  [seg] is the start of the pending verbatim
     segment not yet flushed to the buffer. *)
  let b = ref None in
  let seg = ref 0 in
  let i = ref 0 in
  while !i < n do
    let c = text.[!i] in
    if c = '%' && !i + 1 < n && Util.is_ident_start text.[!i + 1] then begin
      let rec probe k =
        if k <= 0 then None
        else if !i + 1 + k > n then probe (k - 1)
        else
          match Hashtbl.find_opt tbl (String.sub text (!i + 1) k) with
          | Some v -> Some (k, v)
          | None -> probe (k - 1)
      in
      (match probe maxlen with
       | Some (k, v) ->
           let buf =
             match !b with
             | Some buf -> buf
             | None ->
                 let buf = Buffer.create n in
                 b := Some buf; buf
           in
           Buffer.add_substring buf text !seg (!i - !seg);
           Buffer.add_string buf v;
           i := !i + 1 + k;
           seg := !i
       | None ->
           let j = ref (!i + 1) in
           while !j < n && Util.is_ident_char text.[!j] do incr j done;
           i := !j)
    end
    else incr i
  done;
  match !b with
  | None -> text
  | Some buf ->
      Buffer.add_substring buf text !seg (n - !seg);
      Buffer.contents buf

let replace_word text from_name to_name =
  let n = String.length text and m = String.length from_name in
  let b = Buffer.create n in
  let i = ref 0 in
  let in_q = ref false and esc = ref false in
  while !i < n do
    let c = text.[!i] in
    if !esc then begin Buffer.add_char b c; esc := false; incr i end
    else if c = '\\' && !in_q then begin Buffer.add_char b c; esc := true; incr i end
    else if c = '"' then begin Buffer.add_char b c; in_q := not !in_q; incr i end
    else if not !in_q && c = from_name.[0] && !i + m <= n &&
            String.sub text !i m = from_name &&
            (!i = 0 || not (Util.is_ident_char text.[!i - 1])) &&
            (!i + m >= n || not (Util.is_ident_char text.[!i + m])) then begin
      Buffer.add_string b to_name;
      i := !i + m
    end
    else begin Buffer.add_char b c; incr i end
  done;
  Buffer.contents b

(* Raw LHS names of a (possibly unsubstituted) body line, tolerant
   of %parameter prefixes that find_assignment would reject. *)
let raw_lhs_names t =
  if is_label_line t then [ String.sub t 0 (String.length t - 1) ]
  else
    match String.index_opt t '=' with
    | Some i ->
        Util.map String.trim
          (Util.split_on_char ',' (String.sub t 0 i))
    | None -> []

let hygiene_rename ctx ?(exclude = []) body_lines =
  ctx.macro_serial <- ctx.macro_serial + 1;
  let suffix = Printf.sprintf "__m%d" ctx.macro_serial in
  let rename_map : (string, string) Hashtbl.t = Hashtbl.create 32 in
  let defined = Hashtbl.create 32 in
  let exclude_set = Hashtbl.create (max 16 (List.length exclude * 2)) in
  List.iter (fun nm -> Hashtbl.replace exclude_set nm true) exclude;
  (* names arriving via %parameter substitution are caller-visible
     registers/labels by design and must not be renamed *)
  let add_def nm =
    if not (Hashtbl.mem defined nm) && not (Hashtbl.mem exclude_set nm) then begin
      Hashtbl.replace defined nm true;
      Hashtbl.replace rename_map nm (nm ^ suffix)
    end
  in
  List.iter
    (fun raw ->
       let t = Util.strip_comment_trim raw in
       if is_label_line t then add_def (String.sub t 0 (String.length t - 1))
       else
         (match find_assignment t with
          | Some (lhs, _) ->
              List.iter (fun nm -> add_def (String.trim nm))
                (Util.split_on_char ',' lhs)
          | None -> ()))
    body_lines;
  if Hashtbl.length rename_map = 0 then body_lines
  else
    Util.map
      (fun raw ->
         let n = String.length raw in
         (* Lazy buffer, same shape as subst_params_tbl: a line
            with no renamed word is returned as-is. *)
         let b = ref None in
         let seg = ref 0 in
         let in_q = ref false and esc = ref false in
         let i = ref 0 in
         while !i < n do
           let c = raw.[!i] in
           if !esc then begin esc := false; incr i end
           else if c = '\\' && !in_q then begin
             esc := true; incr i
           end
           else if c = '"' then begin
             in_q := not !in_q; incr i
           end
           else if not !in_q && Util.is_ident_start c &&
                   (!i = 0 || not (Util.is_ident_char raw.[!i - 1])) then begin
             let j = ref !i in
             while !j < n && Util.is_ident_char raw.[!j] do incr j done;
             let word = String.sub raw !i (!j - !i) in
             (match Hashtbl.find_opt rename_map word with
              | Some rep ->
                  let buf =
                    match !b with
                    | Some buf -> buf
                    | None ->
                        let buf = Buffer.create n in
                        b := Some buf; buf
                  in
                  Buffer.add_substring buf raw !seg (!i - !seg);
                  Buffer.add_string buf rep;
                  seg := !j
              | None -> ());
             i := !j
           end
           else incr i
         done;
         match !b with
         | None -> raw
         | Some buf ->
             Buffer.add_substring buf raw !seg (n - !seg);
             Buffer.contents buf)
      body_lines

let find_block_end arr start opener closer =
  let depth = ref 1 in
  let i = ref (start + 1) in
  let found = ref None in
  while !i < Array.length arr && !found = None do
    let t = Util.strip_comment_trim arr.(!i).text in
    if starts_word t opener then incr depth
    else if t = closer then begin
      decr depth;
      if !depth = 0 then found := Some !i
    end;
    incr i
  done;
  !found

let eval_if_cond ctx tok ~file ~lineno =
  let tok = String.trim tok in
  if tok = "true" then true
  else if tok = "false" then false
  else if Util.starts_with tok "defined(" && Util.ends_with tok ")" then begin
    let nm =
      String.trim
        (String.sub tok 8 (String.length tok - 9))
    in
    Hashtbl.mem ctx.defs nm
  end
  else
    (match Hashtbl.find_opt ctx.defs tok with
     | Some v -> v <> 0L
     | None ->
         (match parse_int_token tok with
          | Some v -> v <> 0L
          | None ->
              trap_at Trap.Forbidden_syntax ~file ~lineno
                ~msg:(Printf.sprintf "cannot evaluate [IF %s]" tok) ()))

(* [@target-begin] / [@target NAME] / [@target-end] conditional
   blocks (sci decl_materialize): ocaml-sci targets [native], so
   only the native segment is kept.  Markers may be bare lines or
   // comments. *)
let target_marker_of text =
  (* slice probe (compile perf): prescan calls this on every
     [@]/[/] line and the old form trim-allocated the whole line
     (plus a sub+trim for [//] comments) only to fail the prefix
     test on ordinary @extern/@const lines.  In-place equivalent:
     same first-non-ws gate, same optional [//] strip with
     String.trim whitespace after it, same starts_word boundary
     (end of trimmed text, space, or tab), same variant token
     (split_ws separators are space/tab/CR only). *)
  let n = String.length text in
  let i = ref 0 in
  while !i < n
        && (text.[!i] = ' ' || text.[!i] = '\t' || text.[!i] = '\r'
            || text.[!i] = '\n')
  do
    incr i
  done;
  if !i >= n || (text.[!i] <> '@' && text.[!i] <> '/') then None
  else begin
    if text.[!i] = '/' then begin
      if !i + 1 < n && text.[!i + 1] = '/' then begin
        i := !i + 2;
        while !i < n
              && (text.[!i] = ' ' || text.[!i] = '\t' || text.[!i] = '\r'
                  || text.[!i] = '\n' || text.[!i] = '\012')
        do
          incr i
        done
      end
    end;
    (* trimmed end: String.trim also strips trailing whitespace,
       so a marker followed only by whitespace is at end-of-text *)
    let e = ref n in
    while !e > !i
          && (text.[!e - 1] = ' ' || text.[!e - 1] = '\t'
              || text.[!e - 1] = '\r' || text.[!e - 1] = '\n'
              || text.[!e - 1] = '\012')
    do
      decr e
    done;
    let a = !i in
    let has_prefix p =
      let m = String.length p in
      !e - a >= m
      && (let rec eq j = j >= m || (text.[a + j] = p.[j] && eq (j + 1)) in
          eq 0)
      && (!e - a = m || text.[a + m] = ' ' || text.[a + m] = '\t')
    in
    if has_prefix "@target-begin" then Some `Begin
    else if has_prefix "@target-end" then Some `End
    else if has_prefix "@target" then begin
      let j = ref (a + 7) in
      while !j < !e
            && (text.[!j] = ' ' || text.[!j] = '\t' || text.[!j] = '\r'
                || text.[!j] = '\n' || text.[!j] = '\012')
      do
        incr j
      done;
      let k = ref !j in
      while !k < !e
            && text.[!k] <> ' ' && text.[!k] <> '\t' && text.[!k] <> '\r'
      do
        incr k
      done;
      Some (`Variant (String.sub text !j (!k - !j)))
    end
    else None
  end

(* One fused prescan (compile perf): materialize/collect_macros/
   collect_defs each used to exists-scan the whole line list, three
   full passes in the common no-target/no-macro/no-def unit.  First
   non-whitespace char dispatch makes most lines a single char test.
   Verdicts are exact for the list scanned; callers that then filter
   via @target must downgrade macro/def verdicts to unknown. *)
type prescan = { has_target : bool; has_macro : bool; has_def : bool }

(* [forbidden] (root only): also run the forbidden verdict on
   every line in this same traversal and return the first
   candidate instead of trapping -- @target filtering may remove
   that line, and materialize structure errors outrank forbidden,
   so the caller raises the candidate only when no target block
   was present (materialize was then the identity) and otherwise
   discards it and rescans the retained lines.  INCLUDE lines
   must not pass [forbidden]: they were never forbidden-checked. *)
let prescan_lines ?(forbidden = false) lines =
  let ht = ref false and hm = ref false and hd = ref false in
  let cand = ref None in
  List.iter
    (fun ln ->
       if forbidden && !cand = None then
         (match forbidden_token ln with
          | Some tok -> cand := Some (ln, tok)
          | None -> ());
       if not (!ht && !hm && !hd) then
         match first_non_ws ln.text with
         | '@' | '/' ->
             if not !ht && target_marker_of ln.text <> None then ht := true
         | '[' ->
             if not !hm && starts_word ln.text "[MACRO]" then hm := true
         | '#' ->
             if not !hd && starts_word ln.text "#def" then hd := true
         | _ -> ())
    lines;
  ({ has_target = !ht; has_macro = !hm; has_def = !hd }, !cand)

let materialize_target_native ?known lines =
  if known = Some false then lines
  else if known = None
          && not (List.exists (fun ln -> target_marker_of ln.text <> None) lines)
  then lines
  else begin
  let out = ref [] in
  let depth = ref 0 in
  let current = ref false in
  let saw_variant = ref false in
  let selected = ref false in
  let block_line = ref None in
  List.iter
    (fun ln ->
       match target_marker_of ln.text with
       | Some `Begin ->
           if !depth = 0 then begin
             depth := 1; current := false; saw_variant := false; selected := false;
             block_line := Some ln
           end
           else incr depth
       | Some `End ->
           if !depth > 0 then begin
             decr depth;
             if !depth = 0 then begin
               if !saw_variant && not !selected then
                 (match !block_line with
                  | Some bl ->
                      trap_at Trap.Forbidden_syntax ~file:bl.file ~lineno:bl.lineno
                        ~msg:"@target block has no native variant" ()
                  | None -> ());
               current := false; saw_variant := false; selected := false; block_line := None
             end
           end
       | Some (`Variant name) ->
           if !depth = 1 then begin
             saw_variant := true;
             let is_native = name = "native" in
             current := is_native && not !selected;
             if is_native then selected := true
           end
       | None ->
           if !depth = 0 || !current then out := ln :: !out)
    lines;
  if !depth > 0 then
    (match !block_line with
     | Some bl ->
         trap_at Trap.Forbidden_syntax ~file:bl.file ~lineno:bl.lineno
           ~msg:"unterminated @target-begin block" ()
     | None -> ());
  List.rev !out
  end

let rec emit_lines ctx ~depth lines =
  let prev_depth = ctx.macro_depth in
  ctx.macro_depth <- depth;
  (* Array.of_list first so the budget charge is Array.length
     instead of a separate List.length pass over every expansion
     (compile perf); trap order budget-then-depth is unchanged *)
  let arr = Array.of_list lines in
  let n = Array.length arr in
  ctx.expanded_lines <- ctx.expanded_lines + n;
  if ctx.expanded_lines > 10_000_000 then
    Trap.raise_report
      (Trap.make Trap.Macro_recursion_limit
         ~message:"macro expansion budget exceeded 10000000 expanded lines" ());
  (try
     if depth > 256 then
    Trap.raise_report
      (Trap.make Trap.Macro_recursion_limit
         ~message:"macro expansion depth exceeded 256" ());
  let i = ref 0 in
  while !i < n do
    let ln = arr.(!i) in
    (* only [REP/[IF/[ELSE]/... and EXPAND lines need the trimmed
       text here; ordinary lines go straight to classify_line,
       which does its own strip+trim (compile perf) *)
    let c0 = first_non_ws ln.text in
    let t =
      if c0 = '[' || c0 = 'E' then Util.strip_comment_trim ln.text
      else ""
    in
    if starts_word t "[REP" then begin
      let rest = String.trim (String.sub t 4 (String.length t - 4)) in
      let rest =
        if Util.ends_with rest "]" then
          String.trim (String.sub rest 0 (String.length rest - 1))
        else rest
      in
      let count =
        match Hashtbl.find_opt ctx.defs rest with
        | Some v -> Int64.to_int v
        | None ->
            (match parse_int_token rest with
             | Some v -> Int64.to_int v
             | None ->
                 trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                   ~msg:"[REP n] requires an integer or #def count" ())
      in
      (match find_block_end arr !i "[REP" "[END_REP]" with
       | None ->
           trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
             ~msg:"unterminated [REP] (missing [END_REP])" ();
       | Some stop ->
           let body_len = stop - !i - 1 in
           let body = Array.sub arr (!i + 1) body_len |> Array.to_list in
           if count < 0 || (body_len > 0 && count > 10_000_000 / body_len) then
             trap_at Trap.Macro_recursion_limit ~file:ln.file ~lineno:ln.lineno
               ~msg:"[REP n] expansion exceeds 10000000 expanded-line budget" ();
           (* Exclude templates are iteration-invariant: raw LHS
              names are collected once from the body; per iteration
              each is [%i]-substituted and kept iff it still
              contains [%], exactly the old post-substitution
              computation (substitution introduces no [=] or [,],
              so LHS extraction commutes with it). *)
           let exclude_templates =
             Util.concat_map
               (fun bl ->
                  let t = Util.strip_comment_trim bl.text in
                  raw_lhs_names t)
               body
           in
           if count > 0 then begin
             ctx.rep_iters <- ctx.rep_iters + count;
             ctx.rep_body_lines <- ctx.rep_body_lines + count * body_len
           end;
           for iter = 0 to count - 1 do
             (* One substitution table per iteration, shared by
                every body line (was rebuilt per line). *)
             let tbl = subst_table [ ("i", string_of_int iter) ] in
             let subst_lines =
               Util.map
                 (fun bl -> { bl with text = subst_params_tbl bl.text tbl })
                 body
             in
             let renamed_texts =
               hygiene_rename ctx
                 ~exclude:
                   (Util.filter_map
                      (fun nm ->
                         let s = subst_params_tbl nm tbl in
                         if Util.contains s "%" then Some s else None)
                      exclude_templates)
                 (Util.map (fun bl -> bl.text) subst_lines)
             in
             let renamed_lines =
               Util.map2 (fun bl tx -> { bl with text = tx }) subst_lines renamed_texts
             in
             emit_lines ctx ~depth:(depth + 1) renamed_lines
           done;
           i := stop + 1)
    end
    else if starts_word t "[IF" then begin
      let rest = String.trim (String.sub t 3 (String.length t - 3)) in
      let rest =
        if Util.ends_with rest "]" then
          String.trim (String.sub rest 0 (String.length rest - 1))
        else rest
      in
      let cond = eval_if_cond ctx rest ~file:ln.file ~lineno:ln.lineno in
      (* locate ELSE / END_IF at this nesting level *)
      let else_pos = ref None and end_pos = ref None in
      let d = ref 1 and j = ref (!i + 1) in
      while !j < n && !end_pos = None do
        let bt = Util.strip_comment_trim arr.(!j).text in
        if starts_word bt "[IF" then incr d
        else if bt = "[END_IF]" then begin
          decr d;
          if !d = 0 then end_pos := Some !j
        end
        else if bt = "[ELSE]" && !d = 1 && !else_pos = None then else_pos := Some !j;
        incr j
      done;
      (match !end_pos with
       | None ->
           trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
             ~msg:"unterminated [IF] (missing [END_IF])" ();
       | Some stop ->
           let (then_lines, else_lines) =
             match !else_pos with
             | Some ep ->
                 (Array.sub arr (!i + 1) (ep - !i - 1) |> Array.to_list,
                  Array.sub arr (ep + 1) (stop - ep - 1) |> Array.to_list)
             | None ->
                 (Array.sub arr (!i + 1) (stop - !i - 1) |> Array.to_list, [])
           in
           emit_lines ctx ~depth:(depth + 1) (if cond then then_lines else else_lines);
           i := stop + 1)
    end
    else if starts_word t "EXPAND" then begin
      let rest = String.trim (String.sub t 6 (String.length t - 6)) in
      let toks = Util.split_ws rest in
      (match toks with
       | [] ->
           trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
             ~msg:"EXPAND requires a macro name" ();
       | name :: arg_toks ->
           let arg_text =
             let raw =
               String.sub rest (String.length name) (String.length rest - String.length name)
             in
             String.trim raw
           in
           let args =
             if arg_text = "" then []
             else Util.split_top_level_trimmed arg_text ','
           in
           ignore arg_toks;
           let effective_name = if name = "CFG!" then "CFG" else name in
           let emit_synth text =
             classify_line ctx { ln with text }
           in
           let unquote_arg (txt : string) =
             let txt = String.trim txt in
             if Util.starts_with txt "\"" then
               decode_string_literal ~file:ln.file ~lineno:ln.lineno txt
             else txt
           in
           let hex_digits = "0123456789abcdef" in
           let add_hex_escape b c =
             let code = Char.code c in
             Buffer.add_string b "\\x";
             Buffer.add_char b hex_digits.[code lsr 4];
             Buffer.add_char b hex_digits.[code land 15]
           in
           let escape_sa_string content =
             let b = Buffer.create (String.length content + 8) in
             String.iter
               (fun c ->
                  match c with
                  | '"' -> Buffer.add_string b "\\\""
                  | '\\' -> Buffer.add_string b "\\\\"
                  | '\n' -> Buffer.add_string b "\\n"
                  | '\r' -> Buffer.add_string b "\\r"
                  | '\t' -> Buffer.add_string b "\\t"
                  | c when Char.code c < 32 || Char.code c > 126 ->
                      add_hex_escape b c
                  | c -> Buffer.add_char b c)
               content;
             Buffer.contents b
           in
           let hex_escape_bytes content =
             let b = Buffer.create (String.length content * 4) in
             String.iter (add_hex_escape b) content;
             Buffer.contents b
           in
           let read_all_file path =
             match Hashtbl.find_opt ctx.contents (normalize_path path) with
             | Some content -> content
             | None ->
             try
               let ic = open_in_bin path in
               let content = Util.read_channel_capped ic path in
               close_in ic;
               Hashtbl.replace ctx.contents (normalize_path path) content;
               content
             with Sys_error msg ->
               trap_at Trap.Import_resolution_failed ~file:ln.file ~lineno:ln.lineno
                 ~msg ()
             | _ ->
               trap_at Trap.Import_resolution_failed ~file:ln.file ~lineno:ln.lineno
                 ~msg:(Printf.sprintf "cannot read include file '%s'" path) ()
           in
           let handled =
             match name with
             | "LINE!" | "COLUMN!" ->
                 (match args with
                  | [ out_reg ] ->
                      let (n, col) =
                        match ctx.pending_upstream with
                        | Some u -> (u.uline, u.ucol)
                        | None -> (ln.lineno, 1)
                      in
                      let _ = n in
                      let value =
                        if name = "LINE!" then
                          (match ctx.pending_upstream with
                           | Some u -> u.uline
                           | None -> ln.lineno)
                        else col
                      in
                      emit_synth (Printf.sprintf "%s = add 0, %d" out_reg value);
                      true
                  | _ ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:(Printf.sprintf "%s requires one register argument" name) ())
             | "FILE!" | "MODULE_PATH!" ->
                 (match args with
                  | [ out_reg ] ->
                      let cname =
                        Printf.sprintf "__%s_%d_%d"
                          (if name = "FILE!" then "SOURCE_FILE" else "MODULE_PATH")
                          ln.lineno (ctx.const_count)
                      in
                      emit_synth
                        (Printf.sprintf "@const %s = utf8:\"%s\"" cname
                           (escape_sa_string ln.file));
                      if name = "FILE!" then
                        emit_synth (Printf.sprintf "%s = add 0, 0" out_reg);
                      emit_synth (Printf.sprintf "%s = ^%s" out_reg cname);
                      true
                  | _ ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:(Printf.sprintf "%s requires one register argument" name) ())
             | "ENV!" | "OPTION_ENV!" ->
                 (match args with
                  | [ out_reg; key_text ] ->
                      let key = unquote_arg key_text in
                      (match Sys.getenv_opt key with
                       | None ->
                           if name = "ENV!" then
                             trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                               ~msg:(Printf.sprintf "ENV! variable '%s' is not set" key) ()
                           else begin
                             emit_synth
                               (Printf.sprintf "store %s+Option_tag, Option_NONE as u64" out_reg);
                             emit_synth
                               (Printf.sprintf "store %s+Option_value, 0 as u64" out_reg);
                             true
                           end
                       | Some value ->
                           let cname =
                             Printf.sprintf "__ENV_LIT_%d_%d" ln.lineno
                               (ctx.const_count)
                           in
                           emit_synth
                             (Printf.sprintf "@const %s = hex:%s" cname
                                (hex_escape_bytes value));
                           if name = "ENV!" then begin
                             emit_synth
                               (Printf.sprintf "store %s+Slice_ptr, &%s as ptr" out_reg cname);
                             emit_synth
                               (Printf.sprintf "store %s+Slice_len, %d as u64" out_reg
                                  (String.length value))
                           end
                           else begin
                             let slice_reg =
                               Printf.sprintf "__ENV_SLICE_%d_%d" ln.lineno
                                 (ctx.const_count)
                             in
                             emit_synth
                               (Printf.sprintf "%s = stack_alloc Slice_SIZE" slice_reg);
                             emit_synth
                               (Printf.sprintf "store %s+Slice_ptr, &%s as ptr" slice_reg cname);
                             emit_synth
                               (Printf.sprintf "store %s+Slice_len, %d as u64" slice_reg
                                  (String.length value));
                             emit_synth
                               (Printf.sprintf "store %s+Option_tag, Option_SOME as u64" out_reg);
                             emit_synth
                               (Printf.sprintf "store %s+Option_value, %s as ptr" out_reg slice_reg)
                           end;
                           true)
                  | _ ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:(Printf.sprintf "%s requires out_reg, \"KEY\"" name) ())
             | "INCLUDE!" ->
                 (match args with
                  | [ path_text ] ->
                      let raw = unquote_arg path_text in
                      let resolved =
                        if Util.starts_with raw "/" then raw
                        else Filename.concat (dirname ln.file) raw
                      in
                      let resolved =
                        if Sys.file_exists resolved then resolved
                        else begin
                          let rec try_ancestors dir depth =
                            let cand = Filename.concat dir raw in
                            if Sys.file_exists cand then cand
                            else if depth <= 0 then resolved
                            else
                              let parent = dirname dir in
                              if parent = dir then resolved
                              else try_ancestors parent (depth - 1)
                          in
                          try_ancestors (dirname ln.file) 8
                        end
                      in
                      let canon = normalize_path resolved in
                      if List.mem canon ctx.include_stack then
                        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                          ~msg:"include cycle" ();
                      ctx.include_stack <- canon :: ctx.include_stack;
                      (try
                         let inc_lines = collect_file_canon ctx ~sidecar:false canon in
                         let (pre, _) = prescan_lines inc_lines in
                         let inc_lines =
                           materialize_target_native
                             ~known:pre.has_target inc_lines
                         in
                         let macro_known =
                           if pre.has_target then None else Some pre.has_macro
                         in
                         let def_known =
                           if pre.has_target then None else Some pre.has_def
                         in
                         let inc_lines =
                           collect_macros ctx ?known:macro_known inc_lines
                         in
                         let inc_lines =
                           collect_defs ctx ?known:def_known inc_lines
                         in
                         emit_lines ctx ~depth:(depth + 1) inc_lines
                       with exn ->
                         ctx.include_stack <- List.tl ctx.include_stack;
                         raise exn);
                      ctx.include_stack <- List.tl ctx.include_stack;
                      true
                  | _ ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:"INCLUDE! requires one quoted path" ())
             | "INCLUDE_STR!" | "INCLUDE_BYTES!" ->
                 (match args with
                  | [ path_text ] ->
                      let raw = unquote_arg path_text in
                      let resolved =
                        if Util.starts_with raw "/" then raw
                        else Filename.concat (dirname ln.file) raw
                      in
                      let content =
                        let rec try_ancestors dir depth =
                          let cand = Filename.concat dir raw in
                          if Sys.file_exists cand then read_all_file cand
                          else if depth <= 0 then read_all_file resolved
                          else
                            let parent = dirname dir in
                            if parent = dir then read_all_file resolved
                            else try_ancestors parent (depth - 1)
                        in
                        if Sys.file_exists resolved then read_all_file resolved
                        else try_ancestors (dirname ln.file) 8
                      in
                      let cname =
                        Printf.sprintf "__INCLUDE_%d_%d" ln.lineno
                          (ctx.const_count)
                      in
                      if name = "INCLUDE_STR!" then
                        emit_synth
                          (Printf.sprintf "@const %s = utf8:\"%s\"" cname
                             (escape_sa_string content))
                      else
                        emit_synth
                          (Printf.sprintf "@const %s = hex:%s" cname
                             (hex_escape_bytes content));
                      true
                  | _ ->
                      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                        ~msg:"INCLUDE_STR!/BYTES! requires one quoted path" ())
             | _ -> false
           in
           if handled then begin
             ctx.expand_builtin <- ctx.expand_builtin + 1;
             incr i
           end else begin
           (match Hashtbl.find_opt ctx.macros effective_name with
            | None ->
                trap_at Trap.Undefined_macro ~file:ln.file ~lineno:ln.lineno
                  ~msg:(Printf.sprintf "undefined macro '%s'" name)
                  ~hint:"macros are defined with [MACRO] NAME %p ... [END_MACRO]" ();
            | Some mac ->
                ctx.expand_count <- ctx.expand_count + 1;
                ctx.expand_body_lines <- ctx.expand_body_lines + mac.mlen;
                if ctx.expand_prof
                   && not (Hashtbl.mem ctx.expand_seen effective_name)
                then begin
                  Hashtbl.replace ctx.expand_seen effective_name ();
                  ctx.expand_distinct <- ctx.expand_distinct + 1;
                  ctx.expand_distinct_body_lines <-
                    ctx.expand_distinct_body_lines + mac.mlen
                end;
                let tm_sub0 =
                  if ctx.expand_prof then Unix.gettimeofday () else 0.0
                in
                let bindings =
                  let rec bind params args acc =
                    match (params, args) with
                    | [], _ -> acc
                    | [ p ], _ when List.length args > 1 ->
                        (p, String.concat ", " args) :: acc
                    | p :: ps, a :: ars -> bind ps ars ((p, a) :: acc)
                    | _ :: _, [] ->
                        trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
                          ~msg:(Printf.sprintf "macro '%s' called with too few arguments" name) ();
                  in
                  bind mac.mparams args []
                in
                let subst_tbl = subst_table bindings in
                let subst_texts =
                  Util.map (fun b -> subst_params_tbl b subst_tbl) mac.mbody
                in
                let exclude =
                  Util.filter_map
                    (fun (_p, v) ->
                       let v = String.trim v in
                       if Util.is_ident v then Some v else None)
                    bindings
                  @
                  (* names constructed from %parameters (e.g.
                     [async_result_%id_%field]) are caller-visible
                     exports by design and must not be renamed *)
                  (let templates =
                     match mac.mpct_lhs with
                     | Some t -> t
                     | None ->
                         let t =
                           Util.concat_map
                             (fun raw ->
                                let t = Util.strip_comment_trim raw in
                                Util.filter
                                  (fun nm -> Util.contains nm "%")
                                  (raw_lhs_names t))
                             mac.mbody
                         in
                         mac.mpct_lhs <- Some t;
                         t
                   in
                   Util.map (fun nm -> subst_params_tbl nm subst_tbl) templates)
                in
                let tm_hyg0 =
                  if ctx.expand_prof then begin
                    let t = Unix.gettimeofday () in
                    ctx.tm_expand_subst <-
                      ctx.tm_expand_subst +. (t -. tm_sub0);
                    t
                  end else 0.0
                in
                let renamed = hygiene_rename ctx ~exclude subst_texts in
                if ctx.expand_prof then
                  ctx.tm_expand_hygiene <-
                    ctx.tm_expand_hygiene
                    +. (Unix.gettimeofday () -. tm_hyg0);
                let new_lines =
                  Util.map (fun tx -> { ln with text = tx }) renamed
                in
                emit_lines ctx ~depth:(depth + 1) new_lines;
                incr i) end);
    end
    else if t = "[ELSE]" || t = "[END_IF]" || t = "[END_REP]" || t = "[END_MACRO]" then
      trap_at Trap.Forbidden_syntax ~file:ln.file ~lineno:ln.lineno
        ~msg:(Printf.sprintf "unmatched '%s'" t) ()
    else begin
      classify_line ctx ln;
      incr i
    end
  done;
  with exn ->
    ctx.macro_depth <- prev_depth;
    raise exn);
  ctx.macro_depth <- prev_depth

(* ---------------- public entry points ---------------- *)

let profile_enabled () = Sys.getenv_opt "SA_PROFILE" <> None

let flatten_lines ?contents ~extra_paths root_lines =
  let t0 = if profile_enabled () then Unix.gettimeofday () else 0.0 in
  let ctx =
    { seen = Hashtbl.create 32;
      visiting = Hashtbl.create 32;
      defs = Hashtbl.create 64;
      macros = Hashtbl.create 32;
      consts = Hashtbl.create 32;
      extra_paths;
      sigs_rev = []; sig_tbl = Hashtbl.create 64;
      consts_rev = []; const_count = 0;
      inst_buf = [||]; inst_count = 0;
      expanded_counter = 0;
      pending_upstream = None;
      macro_serial = 0;
      sig_counter = 0; include_stack = []; macro_depth = 0; expanded_lines = 0; expand_count = 0; expand_builtin = 0; expand_body_lines = 0; expand_distinct = 0; expand_distinct_body_lines = 0; expand_seen = Hashtbl.create 8; rep_iters = 0; rep_body_lines = 0; tm_expand_subst = 0.0; tm_expand_hygiene = 0.0; expand_prof = profile_enabled ();
      contents = (match contents with Some c -> c | None -> Hashtbl.create 8);
      sidecar_validated = Hashtbl.create 4; intern_buckets = Array.make 1024 []; intern_count = 0; fast_hit = 0; fast_miss = 0; fast_miss_shapes = Hashtbl.create 16 }
  in
  (* Profile segments are split honestly: collect_macros used to
     include materialize + check_forbidden.  Now prescan/materialize/
     forbidden/collect_macros/collect_defs each report only themselves. *)
  let prof = profile_enabled () in
  let now () = if prof then Unix.gettimeofday () else 0.0 in
  let report name t_start lines =
    if prof then begin
      (* elapsed first: argument evaluation order would otherwise
         charge the List.length pass to the segment being reported *)
      let elapsed = Unix.gettimeofday () -. t_start in
      Printf.eprintf "[profile] %s %.3fs lines=%d\n%!" name
        elapsed (List.length lines)
    end
  in
  let (pre, forbidden_cand) = prescan_lines ~forbidden:true root_lines in
  report "prescan+forbidden" t0 root_lines;
  let tm0 = now () in
  let root_lines =
    materialize_target_native ~known:pre.has_target root_lines
  in
  report "materialize" tm0 root_lines;
  let tf0 = now () in
  if pre.has_target then begin
    (* candidate may sit in a filtered segment: rescan retained *)
    List.iter (check_forbidden) root_lines;
    report "forbidden-rescan" tf0 root_lines
  end
  else
    (match forbidden_cand with
     | Some (ln, tok) -> forbidden_bad ln tok
     | None -> ());
  (* @target filtering may have removed the only macro/#def, so the
     prescan verdicts are only exact when no target block was present *)
  let macro_known = if pre.has_target then None else Some pre.has_macro in
  let def_known = if pre.has_target then None else Some pre.has_def in
  let tc0 = now () in
  let after_macros = collect_macros ctx ?known:macro_known root_lines in
  report "collect_macros" tc0 after_macros;
  let td0 = now () in
  let after_defs = collect_defs ctx ?known:def_known after_macros in
  report "collect_defs" td0 after_defs;
  let t1 = if profile_enabled () then Unix.gettimeofday () else 0.0 in
  emit_lines ctx ~depth:0 after_defs;
  if profile_enabled () then begin
    let elapsed = Unix.gettimeofday () -. t1 in
    Printf.eprintf "[profile] emit %.3fs insts~%d\n%!"
      elapsed ctx.inst_count;
    let reuse_lines =
      if ctx.expand_distinct_body_lines > 0 then
        float_of_int ctx.expand_body_lines
        /. float_of_int ctx.expand_distinct_body_lines
      else 0.0
    in
    let sh_share =
      if elapsed > 0.0 then
        (ctx.tm_expand_subst +. ctx.tm_expand_hygiene) /. elapsed *. 100.0
      else 0.0
    in
    Printf.eprintf
      "[profile] expand user=%d builtin=%d distinct=%d body_lines=%d distinct_body_lines=%d reuse_lines=%.2f rep_iters=%d rep_body_lines=%d subst_exclude=%.3fs hygiene=%.3fs sh_share=%.1f%% macros_defined=%d\n%!"
      ctx.expand_count ctx.expand_builtin ctx.expand_distinct
      ctx.expand_body_lines ctx.expand_distinct_body_lines reuse_lines
      ctx.rep_iters ctx.rep_body_lines ctx.tm_expand_subst
      ctx.tm_expand_hygiene sh_share (Hashtbl.length ctx.macros);
    let shapes =
      Hashtbl.fold (fun k v acc -> (v, k) :: acc) ctx.fast_miss_shapes []
      |> List.sort (fun a b -> compare b a)
      |> List.filteri (fun i _ -> i < 12)
      |> List.map (fun (v, k) -> Printf.sprintf "%s:%d" k v)
      |> String.concat ","
    in
    Printf.eprintf "[profile] classify_fast hit=%d miss=%d miss_shapes=%s\n%!"
      ctx.fast_hit ctx.fast_miss shapes
  end;
  { sigs = List.rev_map (fun n -> Hashtbl.find ctx.sig_tbl n) ctx.sigs_rev;
    consts = List.rev ctx.consts_rev;
    insts = (if ctx.inst_count = Array.length ctx.inst_buf then ctx.inst_buf
             else Array.sub ctx.inst_buf 0 ctx.inst_count) }

let parse_file ?(extra_paths = []) ?contents ?root_lines path =
  let ctx0 =
    { seen = Hashtbl.create 8; visiting = Hashtbl.create 8;
      defs = Hashtbl.create 8; macros = Hashtbl.create 8;
      consts = Hashtbl.create 8; extra_paths; sigs_rev = []; sig_tbl = Hashtbl.create 64; consts_rev = []; const_count = 0;
      inst_buf = [||]; inst_count = 0; expanded_counter = 0; pending_upstream = None;
      macro_serial = 0; sig_counter = 0; include_stack = []; macro_depth = 0; expanded_lines = 0; expand_count = 0; expand_builtin = 0; expand_body_lines = 0; expand_distinct = 0; expand_distinct_body_lines = 0; expand_seen = Hashtbl.create 8; rep_iters = 0; rep_body_lines = 0; tm_expand_subst = 0.0; tm_expand_hygiene = 0.0; expand_prof = profile_enabled ();
      contents = (match contents with Some c -> c | None -> Hashtbl.create 8);
      sidecar_validated = Hashtbl.create 4; intern_buckets = Array.make 1024 []; intern_count = 0; fast_hit = 0; fast_miss = 0; fast_miss_shapes = Hashtbl.create 16 }
  in
  let tc0 = if profile_enabled () then Unix.gettimeofday () else 0.0 in
  (* [root_lines] is the collect traversal dependency_manifest
     already ran for the cache key: re-running it on a miss
     re-scanned every closure file and re-resolved every import
     for a byte-identical line list.  The snapshot is exactly
     what collect_file here would rebuild (same ctx discipline,
     sidecars first, imports in place); INCLUDE expansion still
     happens later in flatten_lines with its own seen set. *)
  let lines =
    match root_lines with
    | Some lines -> lines
    | None -> collect_file ctx0 ~sidecar:false path
  in
  if profile_enabled () then begin
    let elapsed = Unix.gettimeofday () -. tc0 in
    Printf.eprintf "[profile] collect_file %.3fs lines=%d\n%!"
      elapsed (List.length lines)
  end;
  flatten_lines ~contents:ctx0.contents ~extra_paths lines

(* Dependency closure for the build-asm content cache: every file
   a load of [path] would read (the file itself, @import targets
   recursively, .sai/.sal sidecars, and INCLUDE!/INCLUDE_STR!/
   INCLUDE_BYTES! targets), resolved by the same rules the parser
   and macro expansion use so the cache key cannot diverge from
   what a real load reads.  Sorted for a stable key.  Raises the
   same traps as a load on cycle/unresolvable import, and Failure
   when an INCLUDE path is not a plain quoted literal (macro
   %param substitution); callers that only want a cache key catch
   and bypass.  Resolution is recomputed on every call, so a
   newly appearing sidecar or a closer INCLUDE ancestor changes
   the closure and rekeys without negative probes in the key. *)
(* Same closure, plus the content of every file the INCLUDE scan
   already read, so cache-key computation does not re-read each
   dependency.  INCLUDE_STR!/INCLUDE_BYTES! targets are in the
   closure but are not scanned, so their content is None and the
   caller reads them itself. *)
let dependency_manifest ?(extra_paths = []) path =
  let ctx0 =
    { seen = Hashtbl.create 8; visiting = Hashtbl.create 8;
      defs = Hashtbl.create 8; macros = Hashtbl.create 8;
      consts = Hashtbl.create 8; extra_paths; sigs_rev = []; sig_tbl = Hashtbl.create 64; consts_rev = []; const_count = 0;
      inst_buf = [||]; inst_count = 0; expanded_counter = 0; pending_upstream = None;
      macro_serial = 0; sig_counter = 0; include_stack = []; macro_depth = 0; expanded_lines = 0; expand_count = 0; expand_builtin = 0; expand_body_lines = 0; expand_distinct = 0; expand_distinct_body_lines = 0; expand_seen = Hashtbl.create 8; rep_iters = 0; rep_body_lines = 0; tm_expand_subst = 0.0; tm_expand_hygiene = 0.0; expand_prof = profile_enabled (); contents = Hashtbl.create 8; sidecar_validated = Hashtbl.create 4; intern_buckets = Array.make 1024 []; intern_count = 0; fast_hit = 0; fast_miss = 0; fast_miss_shapes = Hashtbl.create 16 }
  in
  let root_lines = collect_file ctx0 ~sidecar:false path in
  (* INCLUDE targets: same ancestor search as macro expansion
     (dirname of the including file, then up to 8 ancestors). *)
  let resolve_include ~from_file raw =
    let first =
      if Util.starts_with raw "/" then raw
      else Filename.concat (dirname from_file) raw
    in
    if Sys.file_exists first then first
    else begin
      let rec try_ancestors dir depth =
        let cand = Filename.concat dir raw in
        if Sys.file_exists cand then cand
        else if depth <= 0 then first
        else
          let parent = dirname dir in
          if parent = dir then first else try_ancestors parent (depth - 1)
      in
      try_ancestors (dirname from_file) 8
    end
  in
  let scanned = Hashtbl.create 8 in
  (* collect already read every closure file into ctx0.contents;
     the INCLUDE scan reuses it instead of reading each again *)
  let worklist = ref (Hashtbl.fold (fun k _ acc -> k :: acc) ctx0.seen []) in
  while !worklist <> [] do
    let file = List.hd !worklist in
    worklist := List.tl !worklist;
    if not (Hashtbl.mem scanned file) then begin
      Hashtbl.replace scanned file true;
      let content =
        match Hashtbl.find_opt ctx0.contents file with
        | Some c -> c
        | None ->
            let ic = open_in_bin file in
            let c = Util.read_channel_capped ic file in
            close_in ic;
            Hashtbl.replace ctx0.contents file c;
            c
      in
      let n = String.length content in
      (* INCLUDE inside a [MACRO] body resolves relative to the
         caller file at expansion, not this file, so a static
         scan cannot key it: bypass. *)
      let macro_depth = ref 0 in
      (* Byte-compare prefix test, no substring allocation.
         Candidate search is a single linear pass: pairing two
         String.index_from_opt calls (one for '[', one for 'I')
         rescans to the next '[' on every 'I' candidate, which
         is quadratic on bracket-sparse generated SA (measured
         917s cache-key time on a 20.9MB unit vs 3.4s build).
         Match order and advance steps are unchanged. *)
      let has_prefix i pat =
        let m = String.length pat in
        if i + m > n then false
        else begin
          let rec go j =
            j = m || (content.[i + j] = pat.[j] && go (j + 1))
          in
          go 0
        end
      in
      let rec scan i =
        if i < n then begin
          let rec find_candidate j =
            if j >= n then n
            else match content.[j] with
              | '[' | 'I' -> j
              | _ -> find_candidate (j + 1)
          in
          let next = find_candidate i in
          if next >= n then ()
          else if content.[next] = '[' then begin
            if has_prefix next "[MACRO]" then begin
              incr macro_depth; scan (next + 7)
            end
            else if has_prefix next "[END_MACRO]" then begin
              if !macro_depth > 0 then decr macro_depth;
              scan (next + 11)
            end
            else scan (next + 1)
          end
          else if has_prefix next "INCLUDE!" then begin
            if !macro_depth > 0 then
              failwith "dependency_closure: INCLUDE in macro body";
            handle next true; scan (next + 8)
          end
          else if has_prefix next "INCLUDE_STR!" then begin
            if !macro_depth > 0 then
              failwith "dependency_closure: INCLUDE_STR in macro body";
            handle next false; scan (next + 12)
          end
          else if has_prefix next "INCLUDE_BYTES!" then begin
            if !macro_depth > 0 then
              failwith "dependency_closure: INCLUDE_BYTES in macro body";
            handle next false; scan (next + 14)
          end
          else scan (next + 1)
        end
      and handle i is_sa =
        match String.index_from_opt content i '"' with
        | None -> failwith "dependency_closure: INCLUDE without quoted path"
        | Some q ->
            (match String.index_from_opt content (q + 1) '"' with
             | None -> failwith "dependency_closure: unterminated INCLUDE path"
             | Some e ->
                 let raw = String.sub content (q + 1) (e - q - 1) in
                 if String.contains raw '%' || String.contains raw '\\'
                 then failwith "dependency_closure: non-literal INCLUDE path";
                 let resolved =
                   normalize_path (resolve_include ~from_file:file raw)
                 in
                 if is_sa then begin
                   let before = Hashtbl.length ctx0.seen in
                   ignore (collect_file_canon ctx0 ~sidecar:false resolved);
                   if Hashtbl.length ctx0.seen > before then
                     worklist :=
                       Hashtbl.fold
                         (fun k _ acc ->
                            if Hashtbl.mem scanned k then acc else k :: acc)
                         ctx0.seen !worklist
                 end
                 else Hashtbl.replace ctx0.seen resolved true)
      in
      scan 0
    end
  done;
  let deps =
    Hashtbl.fold (fun k _ acc -> k :: acc) ctx0.seen []
    |> List.sort String.compare
    |> List.map (fun k -> (k, Hashtbl.find_opt ctx0.contents k))
  in
  (* contents table rides along: a cache miss hands it to
     parse_file so the load reuses exactly the bytes the key was
     computed from, instead of reading the closure a third time.
     root_lines rides along too: the miss then skips the collect
     traversal entirely instead of re-scanning the closure. *)
  (deps, ctx0.contents, root_lines)

let dependency_closure ?(extra_paths = []) path =
  let (deps, _, _) = dependency_manifest ~extra_paths path in
  List.map fst deps

let parse_string ?(filename = "<string>") ?(extra_paths = []) source =
  let raw_lines = Util.split_on_char '\n' source in
  let lines =
    Util.mapi
      (fun i s ->
         let s =
           let n = String.length s in
           if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s
         in
         { text = s; file = filename; lineno = i + 1 })
      raw_lines
  in
  (* @import inside a string resolves relative to the virtual file's
     directory (usually the current directory for "<string>"). *)
  let ctx0 =
    { seen = Hashtbl.create 8; visiting = Hashtbl.create 8;
      defs = Hashtbl.create 8; macros = Hashtbl.create 8;
      consts = Hashtbl.create 8; extra_paths; sigs_rev = []; sig_tbl = Hashtbl.create 64; consts_rev = []; const_count = 0;
      inst_buf = [||]; inst_count = 0; expanded_counter = 0; pending_upstream = None;
      macro_serial = 0; sig_counter = 0; include_stack = []; macro_depth = 0; expanded_lines = 0; expand_count = 0; expand_builtin = 0; expand_body_lines = 0; expand_distinct = 0; expand_distinct_body_lines = 0; expand_seen = Hashtbl.create 8; rep_iters = 0; rep_body_lines = 0; tm_expand_subst = 0.0; tm_expand_hygiene = 0.0; expand_prof = profile_enabled (); contents = Hashtbl.create 8; sidecar_validated = Hashtbl.create 4; intern_buckets = Array.make 1024 []; intern_count = 0; fast_hit = 0; fast_miss = 0; fast_miss_shapes = Hashtbl.create 16 }
  in
  let buf = line_buf_create () in
  List.iter
    (fun ln ->
       if is_import_line ln.text then begin
         let p = parse_import_path ln.text ~file:ln.file ~lineno:ln.lineno in
         let resolved =
           resolve_import ~from_file:filename ~extra_paths p
         in
         collect_file_into_canon ctx0 buf ~sidecar:false ~orig:resolved resolved
       end
       else line_buf_push buf ln)
    lines;
  let expanded = line_buf_to_list buf in
  flatten_lines ~contents:ctx0.contents ~extra_paths expanded

(* Shared with the SAB decoder: parse a rendered call argument list. *)
let parse_call_args_text args_text =
  let ctx =
    { seen = Hashtbl.create 4; visiting = Hashtbl.create 4;
      defs = Hashtbl.create 4; macros = Hashtbl.create 4;
      consts = Hashtbl.create 4; extra_paths = []; sigs_rev = []; sig_tbl = Hashtbl.create 64;
      consts_rev = []; const_count = 0; inst_buf = [||]; inst_count = 0; expanded_counter = 0;
      pending_upstream = None; macro_serial = 0; sig_counter = 0;
      include_stack = []; macro_depth = 0; expanded_lines = 0; expand_count = 0; expand_builtin = 0; expand_body_lines = 0; expand_distinct = 0; expand_distinct_body_lines = 0; expand_seen = Hashtbl.create 8; rep_iters = 0; rep_body_lines = 0; tm_expand_subst = 0.0; tm_expand_hygiene = 0.0; expand_prof = profile_enabled (); contents = Hashtbl.create 8; sidecar_validated = Hashtbl.create 4; intern_buckets = Array.make 1024 []; intern_count = 0; fast_hit = 0; fast_miss = 0; fast_miss_shapes = Hashtbl.create 16 }
  in
  parse_call_args ctx args_text ~file:"<sab>" ~lineno:0
