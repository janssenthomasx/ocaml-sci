(* Dead-code elimination for build-asm (user order 2026-12-25,
   modelled on sci's --dce std|full):

   - [Std]  prune only unreachable functions whose body came from
     sa_std (origin path under a sa_std/ directory).  User code is
     always kept, matching sci's default: a library-style unit
     whose entry points are called from elsewhere loses nothing.
   - [Full] prune every unreachable function and every const only
     referenced from pruned functions.
   - [Off]  emit everything (historical output).

   Reachability roots (whole-program mode): [main], @export and
   @ffi_wrapper definitions (C-visible entries), @test and @gpu
   functions.  Edges: direct calls, vtable slots of live consts,
   and -- conservatively -- any value or raw source token in a
   live function (or live const bytes) naming a defined function,
   which covers address-taken callbacks, name-based dispatch and
   Native raw text without needing to model each form.

   Object/runtime modes never prune here: every definition is a
   global sa_f_<name> symbol another unit may reference (the
   caller declares it with a colon-less @export, the definition
   side stays a plain @name), so per-unit reachability cannot
   prove a function dead.  In that pipeline the linker's
   --gc-sections over SA_FUNCTION_SECTIONS is the DCE. *)

open Syntax
open Sa_types

type mode = Off | Std | Full

let mode_name = function Off -> "off" | Std -> "std" | Full -> "full"

let mode_of_string = function
  | "off" | "no" | "0" | "none" -> Some Off
  | "std" -> Some Std
  | "full" | "1" | "all" -> Some Full
  | _ -> None

type result = {
  dead_fids : (int, unit) Hashtbl.t;
  dead_consts : (string, unit) Hashtbl.t;
  live_funcs : int;
  dead_funcs : int;
  dead_insts : int;
  dead_const_count : int;
}

let empty_result =
  { dead_fids = Hashtbl.create 1; dead_consts = Hashtbl.create 1;
    live_funcs = 0; dead_funcs = 0; dead_insts = 0; dead_const_count = 0 }

(* A body is std-origin when its entry instruction was flattened
   from a file under a sa_std/ directory (the import spelling
   sci/ocaml-sci both resolve through SA_STD_PATH). *)
let is_std_origin m (s : func_sig) =
  if not (has_body s) then false
  else if s.entry < 0 || s.entry >= Array.length m.insts then false
  else
    let f = m.insts.(s.entry).origin_file in
    Util.contains f "/sa_std/" || Util.starts_with f "sa_std/"

let is_root (s : func_sig) =
  s.fname = "main"
  || s.fkind = Exported || s.fkind = Ffi_wrapper
  || s.fkind = Test_func || s.fkind = Gpu
  (* referenced only from the emitter's modify-inline template
     (call sa_f_ocaml_modify_slow), never named in SA source,
     so reachability cannot see the edge; pruning it leaves an
     undefined symbol in whole-mode output *)
  || s.fname = "ocaml_modify_slow"

(* Identifier tokens of a text, for the conservative
   name-reference scan. *)
let tokens_of text =
  let n = String.length text in
  let is_id c =
    (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9') || c = '_' || c = '.'
  in
  let acc = ref [] in
  let i = ref 0 in
  while !i < n do
    if is_id text.[!i] then begin
      let j = ref !i in
      while !j < n && is_id text.[!j] do incr j done;
      acc := String.sub text !i (!j - !i) :: !acc;
      i := !j
    end else incr i
  done;
  !acc

let analyze (m : module_) (mode : mode) : result =
  match mode with
  | Off -> empty_result
  (* no entry root at all: a library-style unit, nothing is
     provably dead -- full would prune every definition *)
  | Full
    when not
           (List.exists
              (fun s -> has_body s && is_root s)
              m.sigs) ->
      empty_result
  | Std | Full ->
      (* defined functions by name; duplicate names are kept or
         dropped together (a reference by name cannot tell them
         apart, so marking is by name and liveness is per name) *)
      let defined : (string, func_sig list) Hashtbl.t =
        Hashtbl.create 64
      in
      List.iter
        (fun s ->
           if has_body s then begin
             let prev =
               match Hashtbl.find_opt defined s.fname with
               | Some l -> l | None -> []
             in
             Hashtbl.replace defined s.fname (s :: prev)
           end)
        m.sigs;
      let const_by_name : (string, const_decl) Hashtbl.t =
        Hashtbl.create 64
      in
      List.iter
        (fun c ->
           if not (Hashtbl.mem const_by_name c.cname) then
             Hashtbl.add const_by_name c.cname c)
        m.consts;
      let live_fn : (string, unit) Hashtbl.t = Hashtbl.create 64 in
      let live_const : (string, unit) Hashtbl.t = Hashtbl.create 64 in
      let queue = ref [] in
      let mark_fn name =
        if Hashtbl.mem defined name && not (Hashtbl.mem live_fn name)
        then begin
          Hashtbl.replace live_fn name ();
          queue := `Fn name :: !queue
        end
      in
      let mark_const name =
        if Hashtbl.mem const_by_name name
           && not (Hashtbl.mem live_const name)
        then begin
          Hashtbl.replace live_const name ();
          queue := `Const name :: !queue
        end
      in
      let mark_value = function
        | Reg r -> mark_fn r
        | Const_ref c -> mark_const c; mark_fn c
        | Text_lit t -> mark_fn t
        | Imm _ | Imm_u _ | Float_lit _ -> ()
      in
      let mark_tokens text =
        List.iter
          (fun tok ->
             mark_fn tok;
             (* Native/raw text may spell the emitted label *)
             if Util.starts_with tok "sa_f_" && String.length tok > 5
             then mark_fn (String.sub tok 5 (String.length tok - 5));
             mark_const tok)
          (tokens_of text)
      in
      List.iter
        (fun s ->
           if has_body s
              && (is_root s
                  || (mode = Std && not (is_std_origin m s)))
           then mark_fn s.fname)
        m.sigs;
      while !queue <> [] do
        let item = List.hd !queue in
        queue := List.tl !queue;
        match item with
        | `Const name ->
            (match Hashtbl.find_opt const_by_name name with
             | Some c ->
                 if c.ckind = VTable then
                   List.iter (fun (_, fname) -> mark_fn fname)
                     c.vtable_slots
                 else mark_tokens c.cbytes
             | None -> ())
        | `Fn name ->
            let sigs =
              match Hashtbl.find_opt defined name with
              | Some l -> l | None -> []
            in
            List.iter
              (fun s ->
                 let (lo, hi) = func_range m s in
                 for i = lo to hi - 1 do
                   let inst = m.insts.(i) in
                   (match inst.body with
                    | Call { func; args; _ } ->
                        mark_fn func;
                        List.iter (fun a -> mark_value a.aval) args
                    | Call_indirect { fn; args; _ } ->
                        mark_value fn;
                        List.iter (fun a -> mark_value a.aval) args
                    | Assign { src; _ } -> mark_value src
                    | Store { value; _ } -> mark_value value
                    | Atomic_store { value; _ } -> mark_value value
                    | Cmpxchg { expected; new_value; _ } ->
                        mark_value expected; mark_value new_value
                    | Atomic_rmw { value; _ } -> mark_value value
                    | Op { a; b; c; _ } ->
                        mark_value a;
                        (match b with Some v -> mark_value v | None -> ());
                        (match c with Some v -> mark_value v | None -> ())
                    | Ptr_add { off; _ } -> mark_value off
                    | Alloc { size; _ } -> mark_value size
                    | Return (Some v) -> mark_value v
                    | Panic v -> mark_value v
                    | Panic_msg { code; msg; len } ->
                        mark_value code;
                        (match msg with Some v -> mark_value v | None -> ());
                        (match len with Some v -> mark_value v | None -> ())
                    | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
                        mark_value dst; mark_value src; mark_value n
                    | Memset { dst; val_byte; n } ->
                        mark_value dst; mark_value val_byte; mark_value n
                    | Native text -> mark_tokens text
                    | _ -> ());
                   (* conservative net for forms the structured
                      match does not model (macro residue, spawn
                      entries, name dispatch): any defined name
                      appearing as a token in the live source line
                      keeps that function.  The function's own
                      header line is outside [lo,hi) body insts in
                      practice; self-reference is harmless anyway. *)
                   if inst.raw_text <> "" then mark_tokens inst.raw_text
                 done)
              sigs
      done;
      let dead_fids = Hashtbl.create 64 in
      let dead_funcs = ref 0 and dead_insts = ref 0 in
      let live_funcs = ref 0 in
      List.iter
        (fun s ->
           if has_body s then
             if Hashtbl.mem live_fn s.fname then incr live_funcs
             else begin
               Hashtbl.replace dead_fids s.fid ();
               incr dead_funcs;
               let (lo, hi) = func_range m s in
               dead_insts := !dead_insts + (hi - lo)
             end)
        m.sigs;
      (* Consts carry no origin file, so std mode keeps them all;
         full mode drops consts no live function or live const
         references. *)
      let dead_consts = Hashtbl.create 64 in
      let dead_const_count = ref 0 in
      if mode = Full then
        List.iter
          (fun c ->
             if not (Hashtbl.mem live_const c.cname) then begin
               Hashtbl.replace dead_consts c.cname ();
               incr dead_const_count
             end)
          m.consts;
      { dead_fids; dead_consts; live_funcs = !live_funcs;
        dead_funcs = !dead_funcs; dead_insts = !dead_insts;
        dead_const_count = !dead_const_count }
