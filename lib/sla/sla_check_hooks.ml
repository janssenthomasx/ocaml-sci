(* Independent check hooks (face5, referee J-5
   independent_check_hooks, mirroring src/check_hooks.zig):
   a registry of named, read-only checker hooks.  A source
   file attaches one with [@check_hook <name>;].  A hook may
   only emit a named diagnostic; it receives no writer into
   the AST, the checker state, or codegen, so transformation
   is impossible by construction.

   Built-in hook: [macro_param_audit] — every parameter of
   every user macro in the program must be referenced in the
   macro body (MacroParamUnused).  The reference walk is
   scope-aware: a macro-local binding of the same name
   shadows the parameter from its declaration point to the
   end of its block.  Node kinds the walk does not
   understand ([@handle] discharge, block [using]) mark the
   analysis "unknown", and the hook then stays silent for
   that macro — it never fires on a guess. *)

open Sla_ast

let err span msg = Sla_error.error span msg

(* Pattern binder names, mirroring the referee walker's
   match/let-pattern shadow pushes.  Macro-expansion
   hygienic binders are encoded ["field\x00binder"]; the
   binder half is the environment name.  ["_"] skips. *)
let pattern_binders (pat : pattern) : string list =
  let names =
    match pat.pdesc with
    | PEnum (_, _, names) -> names
    | PSome names | POk names | PErr names -> names
    | PGenericEnum (_, _, _, names) -> names
    | PWildcard | PNone -> []
  in
  List.filter_map
    (fun n ->
       let n =
         match String.index_opt n '\x00' with
         | Some i -> String.sub n (i + 1) (String.length n - i - 1)
         | None -> n
       in
       if n = "_" || n = "" then None else Some n)
    names

type walker = {
  params : string list;
  used : bool array;
  mutable unknown : bool;
}

let note w shadow name =
  if not (List.mem name shadow) then
    List.iteri
      (fun i p -> if p = name then w.used.(i) <- true)
      w.params

let rec walk_block w shadow (b : block) =
  let shadow =
    List.fold_left (fun shadow s -> walk_stmt w shadow s) shadow b.stmts
  in
  match b.tail with
  | Some e -> walk_expr w shadow e
  | None -> ()

and walk_stmt w shadow (s : stmt) : string list =
  match s.sdesc with
  | Let (name, _, value) | Let_const (name, _, value) ->
      walk_expr w shadow value;
      name :: shadow
  | Place_assign (target, _, value) ->
      walk_expr w shadow target;
      walk_expr w shadow value;
      shadow
  | Nullish_assign (target, value) ->
      walk_expr w shadow target;
      walk_expr w shadow value;
      shadow
  | Return value ->
      Option.iter (walk_expr w shadow) value;
      shadow
  | Expr_stmt e ->
      walk_expr w shadow e;
      shadow
  | Block_stmt b | Arena_block b ->
      walk_block w shadow b;
      shadow
  | While (cond, body) ->
      walk_expr w shadow cond;
      walk_block w shadow body;
      shadow
  | For (var, start, stop, body) ->
      walk_expr w shadow start;
      walk_expr w shadow stop;
      walk_block w (var :: shadow) body;
      shadow
  | For_keys (var, recv, body) ->
      walk_expr w shadow recv;
      walk_block w (var :: shadow) body;
      shadow
  | Break | Continue -> shadow
  | Defer e ->
      walk_expr w shadow e;
      shadow
  | Select_stmt arms ->
      List.iter
        (fun arm ->
           let binders =
             match arm.skind with
             | Sel_recv (ch, names) ->
                 walk_expr w shadow ch;
                 List.filter (fun n -> n <> "_" && n <> "") names
             | Sel_send (ch, v) ->
                 walk_expr w shadow ch;
                 walk_expr w shadow v;
                 []
             | Sel_default -> []
             | Sel_timeout e ->
                 walk_expr w shadow e;
                 []
           in
           walk_block w (binders @ shadow) arm.selbody)
        arms;
      shadow
  | Handle_fails _ | Using_stmt _ ->
      (* Not modelled by the referee walker: stay silent
         for this macro rather than firing on a guess. *)
      w.unknown <- true;
      shadow

and walk_expr w shadow (e : expr) =
  match e.edesc with
  | Int_lit _ | Float_lit _ | String_lit _ | Bool_lit _
  | None_ctor ->
      ()
  | Ident name -> note w shadow name
  | Call (name, args) ->
      (* The referee walker notes the callee identifier. *)
      note w shadow name;
      List.iter (walk_expr w shadow) args
  | Binary (_, l, r) ->
      walk_expr w shadow l;
      walk_expr w shadow r
  | Unary (_, e) | Cast (e, _) | Ref e | Ref_mut e | Borrow e
  | Deref e | Try e | Await e | Some_ctor e | Ok_ctor e
  | Err_ctor e | Array_repeat (e, _) ->
      walk_expr w shadow e
  | If_expr (cond, then_b, else_b) ->
      walk_expr w shadow cond;
      walk_block w shadow then_b;
      Option.iter (walk_block w shadow) else_b
  | Array_lit elems -> List.iter (walk_expr w shadow) elems
  | Index (target, index) ->
      walk_expr w shadow target;
      walk_expr w shadow index
  | Struct_lit (_, fields, update) ->
      List.iter (fun (_, v) -> walk_expr w shadow v) fields;
      Option.iter (walk_expr w shadow) update
  | Enum_lit (_, _, fields) ->
      List.iter (fun (_, v) -> walk_expr w shadow v) fields
  | Field (e, _) -> walk_expr w shadow e
  | Method_call (recv, _, args) ->
      walk_expr w shadow recv;
      List.iter (walk_expr w shadow) args
  | Assoc_call (_, _, args) -> List.iter (walk_expr w shadow) args
  | Match_expr (scrut, arms) ->
      walk_expr w shadow scrut;
      List.iter
        (fun arm ->
           let shadow = pattern_binders arm.pat @ shadow in
           Option.iter (walk_expr w shadow) arm.guard;
           walk_block w shadow arm.body)
        arms
  | Switch_expr (scrut, cases) ->
      walk_expr w shadow scrut;
      List.iter (fun c -> walk_block w shadow c.sbody) cases
  | Closure (params, body) ->
      let shadow =
        List.map (fun p -> p.cpname) params @ shadow
      in
      walk_expr w shadow body
  | Apply (f, args) ->
      walk_expr w shadow f;
      List.iter (walk_expr w shadow) args
  | Generic_call (_, _, args) ->
      List.iter (walk_expr w shadow) args
  | Generic_struct_lit (_, _, fields, update) ->
      List.iter (fun (_, v) -> walk_expr w shadow v) fields;
      Option.iter (walk_expr w shadow) update
  | Generic_enum_lit (_, _, _, fields) ->
      List.iter (fun (_, v) -> walk_expr w shadow v) fields
  | Opt_chain (recv, _, template) ->
      walk_expr w shadow recv;
      walk_expr w shadow template
  | Go_spawn (_, e) -> walk_expr w shadow e
  | Unsafe_expr b -> walk_block w shadow b
  | Nullish (l, r) ->
      walk_expr w shadow l;
      walk_expr w shadow r

let macro_param_audit span (macros : (string, macro_decl) Hashtbl.t) =
  (* Deterministic order (the referee iterates its hash map;
     sorted order keeps diagnostics stable here). *)
  let decls =
    Hashtbl.fold (fun _ m acc -> m :: acc) macros []
    |> List.sort (fun a b -> compare a.mname b.mname)
  in
  List.iter
    (fun m ->
       if m.mparams <> [] then begin
         let w =
           { params = List.map (fun p -> p.mpname) m.mparams;
             used = Array.make (List.length m.mparams) false;
             unknown = false }
         in
         walk_block w [] m.mbody;
         if not w.unknown then
           List.iteri
             (fun i p ->
                if not w.used.(i) then
                  err span
                    (Printf.sprintf
                       "MacroParamUnused: parameter `%s` of macro \
                        `%s` is never referenced in the macro body"
                       p.mpname m.mname))
             m.mparams
       end)
    decls

let run span name macros =
  match name with
  | "macro_param_audit" -> macro_param_audit span macros
  | _ ->
      err span
        (Printf.sprintf
           "UnknownCheckHook: no check hook is registered under \
            the name `%s`"
           name)
