(* SLA frontend entry points: source -> SA text, and source ->
   verified SA module through the existing ocaml-sci pipeline. *)

let compile_to_sa src =
  let prog = Sla_parser.parse_source src in
  Sla_lower.lower_program prog

let compile_and_verify ?(filename = "<sla>") src =
  let sa = compile_to_sa src in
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
