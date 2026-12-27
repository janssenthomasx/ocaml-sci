(* SLA frontend entry points: source -> SA text, and source ->
   verified SA module through the existing ocaml-sci pipeline. *)

let compile_to_sa ?filename
    ?(decl_target = Sla_decl_target.Native) src =
  Sla_error.set_filename
    (match filename with Some f -> f | None -> "<input>");
  Sla_error.reset_warnings ();
  Sla_error.set_rattle_compat false;
  (* Target-conditional declarations reduce to this target's
     variant before anything else sees the source (referee:
     native everywhere except build-wasm).  Materializing the
     root here means the defcache below only ever keys on
     marker-free text; disk deps with markers are refused by
     the defcache audit/splice guards and take [whole], where
     expand_source materializes them.  A wasm32 compile never
     touches the native-keyed defcache. *)
  let src = Sla_decl_target.materialize decl_target src in
  (* Slabob R5-B: a [.rt] file is Rattle source fed
     unchanged; [@rattle_compat;] is implied (prepended on
     the first line so line numbers hold).  Rattle sources
     bypass the definition cache: whole-program module
     files are dependencies the cache key does not cover. *)
  let is_rt =
    match filename with
    | Some f -> Filename.check_suffix f ".rt"
    | None -> false
  in
  let src =
    if
      is_rt
      && not
           (let needle = "@rattle_compat" in
            let n = String.length src and m = String.length needle in
            let rec go i =
              i + m <= n && (String.sub src i m = needle || go (i + 1))
            in
            go 0)
    then "@rattle_compat; " ^ src
    else src
  in
  let rattle =
    is_rt
    || (let needle = "@rattle_compat" in
        let n = String.length src and m = String.length needle in
        let rec go i =
          i + m <= n && (String.sub src i m = needle || go (i + 1))
        in
        go 0)
  in
  let whole () =
    let prog =
      match filename with
      | Some f when f <> "<sla>" && f <> "<test>" ->
          Sla_import.expand_source ~decl_target ~filename:f
            ~dir:(Filename.dirname f) src
      | _ ->
          (* In-memory source: still expand imports so modelled
             sa_std surfaces (sai externs, status.sla consts)
             resolve exactly as for a file; unmodelled imports
             keep their Import declaration for the lowering's
             resolved-surface check. *)
          Sla_import.expand_source ~decl_target ~dir:"." src
    in
    Sla_lower.lower_program prog
  in
  (* Layer 2b step 16 wiring, behind SLA_DEFCACHE (default
     on; SLA_DEFCACHE=0/false/off restores the old path
     byte-for-byte with no cache read or written, and any
     cache doubt falls back to [whole]).  Enabled, a real
     file without
     [@import] goes through the persisted prev pair: its raw
     source is the expanded text a splice needs, and the
     filename is the cache key.  Layer 2b step 36: an enabled
     real file WITH [@import] goes through
     compile_import_or_whole (gather dep texts, re-prove the
     persisted textual entry for this root, mint only on a
     fresh byte-equal probe); the textual compile is a plain
     parse+lower of the concatenated text.  Anonymous and
     test sources keep the whole path; any cache doubt falls
     back to [whole] inside either entry. *)
  match filename with
  | Some f
    when f <> "<sla>" && f <> "<test>"
         && decl_target = Sla_decl_target.Native
         && (not rattle)
         && Sla_def_cache.enabled_of_env () ->
      if Sla_def_cache.has_import src then
        fst
          (Sla_def_cache.compile_import_or_whole ~enabled:true
             ~expand_prog:
               (Some
                  (fun () ->
                    Sla_import.expand_source
                      ~dir:(Filename.dirname f) src))
             ~cache_dir:(Sla_def_cache.cache_dir_of_env ())
             ~source_dir:(Filename.dirname f) ~key:f ~root:src
             ~compile_textual:(fun text ->
               Sla_lower.lower_program
                 (Sla_parser.parse_source text))
             ~whole)
      else
        fst
          (Sla_def_cache.compile_cached_or_whole ~enabled:true
             ~dir:(Sla_def_cache.cache_dir_of_env ()) ~key:f
             ~source:src ~whole)
  | _ -> whole ()

let compile_and_verify ?(filename = "<sla>") src =
  let sa = compile_to_sa ~filename src in
  let m = Compile.load_source ~filename sa in
  ignore (Compile.verify m);
  m

let run_main ?(filename = "<sla>") src =
  let m = compile_and_verify ~filename src in
  let out = Buffer.create 256 in
  let code =
    Interp.run_module m ~argv:[ filename ] ~gas_limit:None
      ~stdout:(Buffer.add_string out) ~stderr:(fun _ -> ())
  in
  (code, Buffer.contents out)
