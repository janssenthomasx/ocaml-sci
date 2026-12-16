(* x86-64 GNU assembler emitter ([sa build-asm] equivalent).

   Output is a self-contained Intel-syntax assembly file: assemble
   and link standalone with [as] + [ld] (no libc needed):

       as -o prog.o prog.s && ld -o prog prog.o && ./prog

   Design (mirrors the interpreter semantics exactly):
   - every SA register lives in a fixed [rbp]-relative stack slot;
   - the heap is a static 16 MiB .bss arena with a bump cursor
     ([alloc] never frees; [Release] is a no-op at machine level);
   - [stack_alloc] subtracts from rsp (slots are rbp-relative, so
     this is safe) and never returns the space until the epilogue;
   - fallible results follow an ocaml-sci-local convention:
     status in eax, value in rdx (float values in xmm0);
   - a few externs are implemented inline (sa_print_bytes,
     sys_print, sys_exit, sys_argc, sys_argv); any other extern gets
     a stub that exits 99 so missing runtime support fails loudly
     instead of linking silently to garbage.  Delete those stubs
     to link a real runtime instead.

   Unsupported here (Emit_error): [$native$] escapes and va_*.
   Atomics lower to plain (non-locked) instructions: correct for
   the single-threaded programs the other backends target, noted
   as a limitation in docs/MIGRATION.md. *)

open Syntax
open Sa_types

exception Emit_error of string

let emit_error msg = raise (Emit_error msg)

let sanitize s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
       if (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
          (c >= '0' && c <= '9') || c = '_' || c = '.'
       then Buffer.add_char b c
       else Buffer.add_char b '_')
    s;
  Buffer.contents b

let fn_label fsig =
  if fsig.fkind = Test_func then Printf.sprintf "_sa_test_%d" fsig.fid
  else Printf.sprintf "sa_f_%s" (sanitize fsig.fname)

let escape_ascii s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
       let code = Char.code c in
       if c = '"' then Buffer.add_string b "\\\""
       else if c = '\\' then Buffer.add_string b "\\\\"
       else if code >= 32 && code <= 126 then Buffer.add_char b c
       else Buffer.add_string b (Printf.sprintf "\\%03o" code))
    s;
  Buffer.contents b

type fnctx = {
  buf : Buffer.t;
  fsig : func_sig;
  slots : (string, int) Hashtbl.t;
  reg_ty : (string, prim_type) Hashtbl.t;
  texts : (string, string) Hashtbl.t;
  mutable fallible_regs : (string, bool) Hashtbl.t;
  mutable tmp_counter : int;
}

let fresh_label ctx hint =
  ctx.tmp_counter <- ctx.tmp_counter + 1;
  Printf.sprintf ".L%s_%s_%d" (sanitize ctx.fsig.fname) hint ctx.tmp_counter

let emit ctx s = Buffer.add_string ctx.buf s; Buffer.add_char ctx.buf '\n'

let slot_offset ctx name =
  match Hashtbl.find_opt ctx.slots name with
  | Some off -> off
  | None ->
      (* should not happen after the collection pass *)
      emit ctx (Printf.sprintf "    # WARNING: unallocated slot for %s" name);
      0

let slot_op ctx name = Printf.sprintf "[rbp%d]" (slot_offset ctx name)
let status_slot_name r = r ^ "\000status"

let text_label ctx s =
  match Hashtbl.find_opt ctx.texts s with
  | Some l -> l
  | None ->
      let l = Printf.sprintf "sa_text_%d" (Hashtbl.length ctx.texts) in
      Hashtbl.replace ctx.texts s l;
      l

let load_op ctx reg operand =
  match operand with
  | Reg r -> emit ctx (Printf.sprintf "    mov %s, %s" reg (slot_op ctx r))
  | Const_ref n ->
      emit ctx (Printf.sprintf "    lea %s, [rip + sa_const_%s]" reg (sanitize n))
  | Imm n -> emit ctx (Printf.sprintf "    mov %s, %Ld" reg n)
  | Imm_u n -> emit ctx (Printf.sprintf "    mov %s, %Ld" reg n)
  | Float_lit f ->
      emit ctx (Printf.sprintf "    mov %s, %Ld" reg (Int64.bits_of_float f))
  | Text_lit s ->
      emit ctx (Printf.sprintf "    lea %s, [rip + %s]" reg (text_label ctx s))

let store_op ctx reg dst = emit ctx (Printf.sprintf "    mov %s, %s" (slot_op ctx dst) reg)

let mask_imm ty =
  Int64.sub (Int64.shift_left 1L (prim_type_bits ty)) 1L

let mask_imm_of_bits bits =
  Int64.sub (Int64.shift_left 1L bits) 1L

let needs_truncation ty bits = prim_type_bits ty < bits

let local_label ctx name =
  Printf.sprintf ".L%s_%s" (sanitize ctx.fsig.fname) (sanitize name)

let ret_label ctx = local_label ctx "ret"

let width_suffix = function
  | I1 | I8 | U8 -> "byte ptr"
  | I16 | U16 -> "word ptr"
  | I32 | U32 | F32 -> "dword ptr"
  | _ -> "qword ptr"

let mem_ref addr_reg offset =
  let off = Int64.to_int offset in
  if off = 0 then Printf.sprintf "[%s]" addr_reg
  else if off > 0 then Printf.sprintf "[%s + %d]" addr_reg off
  else Printf.sprintf "[%s - %d]" addr_reg (-off)

let emit_load ctx dst ty base offset =
  load_op ctx "rax" (Reg base);
  (match ty with
   | I8 -> emit ctx (Printf.sprintf "    movsx rax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | U8 | I1 -> emit ctx (Printf.sprintf "    movzx rax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | I16 -> emit ctx (Printf.sprintf "    movsx rax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | U16 -> emit ctx (Printf.sprintf "    movzx rax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | I32 -> emit ctx (Printf.sprintf "    movsx rax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | U32 -> emit ctx (Printf.sprintf "    mov eax, %s %s" (width_suffix ty) (mem_ref "rax" offset))
   | F32 ->
       emit ctx (Printf.sprintf "    movss xmm0, %s %s" (width_suffix ty) (mem_ref "rax" offset));
       emit ctx "    cvtss2sd xmm0, xmm0";
       emit ctx "    movq rax, xmm0"
   | F64 ->
       emit ctx (Printf.sprintf "    movsd xmm0, %s %s" (width_suffix ty) (mem_ref "rax" offset));
       emit ctx "    movq rax, xmm0"
   | _ -> emit ctx (Printf.sprintf "    mov rax, %s" (mem_ref "rax" offset)));
  store_op ctx "rax" dst

let emit_store ctx base offset value ty =
  let sty = match ty with Some t -> t | None -> U64 in
  load_op ctx "rcx" value;
  load_op ctx "rax" (Reg base);
  (match sty with
   | F32 ->
       emit ctx "    movq xmm0, rcx";
       emit ctx "    cvtsd2ss xmm0, xmm0";
       emit ctx (Printf.sprintf "    movss %s, xmm0" (mem_ref "rax" offset))
   | F64 ->
       emit ctx "    movq xmm0, rcx";
       emit ctx (Printf.sprintf "    movsd %s, xmm0" (mem_ref "rax" offset))
   | I1 | I8 | U8 ->
       emit ctx (Printf.sprintf "    mov %s, cl" (mem_ref "rax" offset))
   | I16 | U16 ->
       emit ctx (Printf.sprintf "    mov %s, cx" (mem_ref "rax" offset))
   | I32 | U32 ->
       emit ctx (Printf.sprintf "    mov %s, ecx" (mem_ref "rax" offset))
   | _ -> emit ctx (Printf.sprintf "    mov %s, rcx" (mem_ref "rax" offset)))

let emit_op ctx dst op a b c target_ty =
  let lhs_ty =
    match a with
    | Reg r ->
        (match Hashtbl.find_opt ctx.reg_ty r with Some t -> t | None -> I64)
    | Float_lit _ -> F64
    | Const_ref _ | Text_lit _ -> Ptr
    | Imm _ | Imm_u _ -> I64
  in
  let unsigned_lhs =
    match lhs_ty with U8 | U16 | U32 | U64 -> true | _ -> false
  in
  ignore c;
  let trunc () =
    match target_ty with
    | Some t when needs_truncation t 64 ->
        (* AND r/m64,imm32 sign-extends: masks above 31 bits must go
           through a register (rcx is dead at this point) *)
        if prim_type_bits t >= 32 then begin
          emit ctx (Printf.sprintf "    mov rcx, %Ld" (mask_imm t));
          emit ctx "    and rax, rcx"
        end
        else emit ctx (Printf.sprintf "    and rax, %Ld" (mask_imm t))
    | _ -> ()
  in
  let b_required () =
    match b with
    | Some v -> v
    | None -> emit_error (Printf.sprintf "op '%s' missing second operand" (op_kind_name op))
  in
  (match op with
   | Op_add | Op_sub | Op_mul | Op_and | Op_or | Op_xor ->
       load_op ctx "rax" a;
       load_op ctx "rcx" (b_required ());
       let mnemonic =
         match op with
         | Op_add -> "add" | Op_sub -> "sub" | Op_mul -> "imul"
         | Op_and -> "and" | Op_or -> "or" | _ -> "xor"
       in
       emit ctx (Printf.sprintf "    %s rax, rcx" mnemonic);
       trunc ();
       store_op ctx "rax" dst
   | Op_sdiv | Op_div | Op_udiv | Op_srem | Op_rem | Op_urem ->
       load_op ctx "rcx" (b_required ());
       load_op ctx "rax" a;
       let use_unsigned =
         op = Op_udiv || op = Op_urem ||
         ((op = Op_div || op = Op_rem) && unsigned_lhs)
       in
       if use_unsigned then begin
         emit ctx "    xor edx, edx";
         emit ctx "    div rcx"
       end
       else begin
         emit ctx "    cqo";
         emit ctx "    idiv rcx"
       end;
       (match op with
        | Op_srem | Op_rem | Op_urem -> emit ctx "    mov rax, rdx" | _ -> ());
       trunc ();
       store_op ctx "rax" dst
   | Op_neg ->
       load_op ctx "rax" a;
       emit ctx "    neg rax";
       trunc ();
       store_op ctx "rax" dst
   | Op_not ->
       load_op ctx "rax" a;
       emit ctx "    not rax";
       trunc ();
       store_op ctx "rax" dst
   | Op_shl | Op_lshr | Op_ashr | Op_shr ->
       load_op ctx "rcx" (b_required ());
       emit ctx "    and rcx, 63";
       load_op ctx "rax" a;
       let logical_shift =
         op = Op_lshr || (op = Op_shr && unsigned_lhs)
       in
       if logical_shift && prim_type_bits lhs_ty < 64 then begin
         if prim_type_bits lhs_ty >= 32 then begin
           emit ctx (Printf.sprintf "    mov rdx, %Ld" (mask_imm lhs_ty));
           emit ctx "    and rax, rdx"
         end
         else emit ctx (Printf.sprintf "    and rax, %Ld" (mask_imm lhs_ty))
       end;
       let mnemonic =
         match op with
         | Op_shl -> "shl"
         | Op_lshr -> "shr"
         | Op_shr -> if unsigned_lhs then "shr" else "sar"
         | _ -> "sar"
       in
       emit ctx (Printf.sprintf "    %s rax, cl" mnemonic);
       trunc ();
       store_op ctx "rax" dst
   | Op_eq | Op_ne | Op_slt | Op_sle | Op_sgt | Op_sge | Op_ult | Op_ule
   | Op_ugt | Op_uge | Op_gt | Op_lt ->
       load_op ctx "rax" a;
       load_op ctx "rcx" (b_required ());
       emit ctx "    cmp rax, rcx";
       let cc =
         match op with
         | Op_eq -> "e" | Op_ne -> "ne"
         | Op_slt -> "l" | Op_sle -> "le"
         | Op_sgt -> "g" | Op_sge -> "ge"
         | Op_lt -> if unsigned_lhs then "b" else "l"
         | Op_gt -> if unsigned_lhs then "a" else "g"
         | Op_ult -> "b" | Op_ule -> "be" | Op_ugt -> "a" | _ -> "ae"
       in
       emit ctx (Printf.sprintf "    set%s al" cc);
       emit ctx "    movzx rax, al";
       store_op ctx "rax" dst
   | Op_fadd | Op_fsub | Op_fmul | Op_fdiv ->
       load_op ctx "rax" a;
       emit ctx "    movq xmm0, rax";
       load_op ctx "rcx" (b_required ());
       emit ctx "    movq xmm1, rcx";
       let mnemonic =
         match op with
         | Op_fadd -> "addsd" | Op_fsub -> "subsd"
         | Op_fmul -> "mulsd" | _ -> "divsd"
       in
       emit ctx (Printf.sprintf "    %s xmm0, xmm1" mnemonic);
       emit ctx "    movq rax, xmm0";
       store_op ctx "rax" dst
   | Op_fneg ->
       load_op ctx "rax" a;
       emit ctx "    movq xmm0, rax";
       emit ctx "    mov rax, 1";
       emit ctx "    shl rax, 63";
       emit ctx "    movq xmm1, rax";
       emit ctx "    xorps xmm0, xmm1";
       emit ctx "    movq rax, xmm0";
       store_op ctx "rax" dst
   | Op_fcmp_eq | Op_fcmp_ne | Op_fcmp_lt | Op_fcmp_le | Op_fcmp_gt | Op_fcmp_ge ->
       load_op ctx "rax" a;
       emit ctx "    movq xmm0, rax";
       load_op ctx "rcx" (b_required ());
       emit ctx "    movq xmm1, rcx";
       emit ctx "    ucomisd xmm0, xmm1";
       let cc =
         match op with
         | Op_fcmp_eq -> "e" | Op_fcmp_ne -> "ne"
         | Op_fcmp_lt -> "b" | Op_fcmp_le -> "be"
         | Op_fcmp_gt -> "a" | _ -> "ae"
       in
       emit ctx (Printf.sprintf "    set%s al" cc);
       emit ctx "    movzx rax, al";
       store_op ctx "rax" dst
   | Op_trunc ->
       load_op ctx "rax" a;
       trunc ();
       (match target_ty with
        | Some (I1 | I8 | I16 | I32) ->
            let bits = prim_type_bits (Option.get target_ty) in
            emit ctx (Printf.sprintf "    mov rcx, %d" (64 - bits));
            emit ctx "    shl rax, cl";
            emit ctx "    sar rax, cl"
        | _ -> ());
       store_op ctx "rax" dst
   | Op_zext ->
       load_op ctx "rax" a;
       let src_bits = prim_type_bits lhs_ty in
       if src_bits < 64 then begin
         if src_bits >= 32 then begin
           emit ctx (Printf.sprintf "    mov rcx, %Ld" (mask_imm_of_bits src_bits));
           emit ctx "    and rax, rcx"
         end
         else emit ctx (Printf.sprintf "    and rax, %Ld" (mask_imm_of_bits src_bits))
       end;
       store_op ctx "rax" dst
   | Op_sext ->
       load_op ctx "rax" a;
       (match target_ty with
        | Some t when prim_type_bits t < 64 ->
            let shift = 64 - prim_type_bits t in
            emit ctx (Printf.sprintf "    mov rcx, %d" shift);
            emit ctx "    shl rax, cl";
            emit ctx "    sar rax, cl"
        | _ -> ());
       store_op ctx "rax" dst
   | Op_fptosi ->
       load_op ctx "rax" a;
       emit ctx "    movq xmm0, rax";
       emit ctx "    cvttsd2si rax, xmm0";
       trunc ();
       store_op ctx "rax" dst
   | Op_sitofp ->
       load_op ctx "rax" a;
       emit ctx "    cvtsi2sd xmm0, rax";
       emit ctx "    movq rax, xmm0";
       store_op ctx "rax" dst
   | Op_uitofp ->
       let l_ok = fresh_label ctx "uitofp_ok" in
       let l_done = fresh_label ctx "uitofp_done" in
       load_op ctx "rax" a;
       emit ctx "    test rax, rax";
       emit ctx (Printf.sprintf "    jns %s" l_ok);
       emit ctx "    btc rax, 63";
       emit ctx "    cvtsi2sd xmm0, rax";
       emit ctx "    mov rax, 0x43e0000000000000";
       emit ctx "    movq xmm1, rax";
       emit ctx "    addsd xmm0, xmm1";
       emit ctx (Printf.sprintf "    jmp %s" l_done);
       emit ctx (Printf.sprintf "%s:" l_ok);
       emit ctx "    cvtsi2sd xmm0, rax";
       emit ctx (Printf.sprintf "%s:" l_done);
       emit ctx "    movq rax, xmm0";
       store_op ctx "rax" dst
   | Op_fptrunc ->
       load_op ctx "rax" a;
       emit ctx "    movq xmm0, rax";
       (match target_ty with
        | Some F32 ->
            emit ctx "    cvtsd2ss xmm0, xmm0";
            emit ctx "    cvtss2sd xmm0, xmm0";
            emit ctx "    movq rax, xmm0"
        | _ -> ());
       store_op ctx "rax" dst
   | Op_fpext ->
       (* internal representation is already double *)
       load_op ctx "rax" a;
       store_op ctx "rax" dst
   | Op_bitcast ->
       (match target_ty with
        | Some t when is_integer t && is_float lhs_ty ->
            load_op ctx "rax" a;
            if lhs_ty = F32 then begin
              emit ctx "    movq xmm0, rax";
              emit ctx "    cvtsd2ss xmm0, xmm0";
              emit ctx "    movd eax, xmm0"
            end;
            trunc ();
            (match t with
             | I1 | I8 | I16 | I32 ->
                 let bits = prim_type_bits t in
                 emit ctx (Printf.sprintf "    mov rcx, %d" (64 - bits));
                 emit ctx "    shl rax, cl";
                 emit ctx "    sar rax, cl"
             | _ -> ());
            store_op ctx "rax" dst
        | Some t when is_float t && is_integer lhs_ty ->
            load_op ctx "rax" a;
            if t = F32 then begin
              emit ctx "    movd xmm0, eax";
              emit ctx "    cvtss2sd xmm0, xmm0";
              emit ctx "    movq rax, xmm0"
            end;
            store_op ctx "rax" dst
        | _ ->
            load_op ctx "rax" a;
            trunc ();
            (match target_ty with
             | Some (I1 | I8 | I16 | I32) when is_integer lhs_ty ->
                 let bits = prim_type_bits (Option.get target_ty) in
                 emit ctx (Printf.sprintf "    mov rcx, %d" (64 - bits));
                 emit ctx "    shl rax, cl";
                 emit ctx "    sar rax, cl"
             | _ -> ());
            store_op ctx "rax" dst)
   | Op_ctsel ->
       load_op ctx "rax" (Option.value ~default:(Imm 0L) b);
       load_op ctx "rcx" (Option.value ~default:(Imm 0L) c);
       load_op ctx "rdx" a;
       emit ctx "    test rdx, rdx";
       emit ctx "    cmove rax, rcx";
       store_op ctx "rax" dst
   | Op_ctsel_mask ->
       load_op ctx "rax" a;
       emit ctx "    test rax, rax";
       emit ctx "    setne dl";
       emit ctx "    movzx rdx, dl";
       emit ctx "    neg rdx";
       load_op ctx "rax" (Option.value ~default:(Imm 0L) b);
       emit ctx "    and rax, rdx";
       emit ctx "    not rdx";
       load_op ctx "rcx" (Option.value ~default:(Imm 0L) c);
       emit ctx "    and rcx, rdx";
       emit ctx "    or rax, rcx";
       store_op ctx "rax" dst
   | _ ->
       emit_error
         (Printf.sprintf "op '%s' is not supported by the asm emitter" (op_kind_name op)))

let arg_regs = [| "rdi"; "rsi"; "rdx"; "rcx"; "r8"; "r9" |]

let emit_push_stack_args ctx args =
  let n = List.length args in
  (* push stack arguments right-to-left so arg 7 lands at [rsp] *)
  let rec go i =
    if i >= 6 then begin
      let a = List.nth args i in
      load_op ctx "rax" a.aval;
      emit ctx "    push rax";
      go (i - 1)
    end
  in
  go (n - 1)

let emit_call ctx ~dst ~target_label ~args ~fallible ~ret_ty =
  let n = List.length args in
  let extra = max 0 (n - 6) in
  emit_push_stack_args ctx args;
  List.iteri
    (fun i a ->
       if i < 6 then load_op ctx arg_regs.(i) a.aval)
    args;
  emit ctx (Printf.sprintf "    call %s" target_label);
  if extra > 0 then
    emit ctx (Printf.sprintf "    add rsp, %d" (8 * extra));
  (match dst with
   | None -> ()
   | Some d ->
       if fallible then begin
         ignore (Hashtbl.replace ctx.fallible_regs d true);
         emit ctx "    movsxd rax, eax";
         store_op ctx "rax" (status_slot_name d);
         store_op ctx "rdx" d
       end
       else if ret_ty = F32 || ret_ty = F64 then begin
         (* internal convention: float registers hold f64 bits;
            defined callees return widened doubles in xmm0 *)
         emit ctx "    movq rax, xmm0";
         store_op ctx "rax" d
       end
       else store_op ctx "rax" d)

let collect_regs_in_value regs v =
  match v with Reg r -> if not (List.mem r !regs) then regs := r :: !regs | _ -> ()

let collect_regs_in_inst regs inst =
  let add r = if not (List.mem r !regs) then regs := r :: !regs in
  let addv v = collect_regs_in_value regs v in
  match inst.body with
  | Alloc { dst; size; _ } -> add dst; addv size
  | Load { dst; base; _ } -> add dst; add base
  | Store { base; value; _ } -> add base; addv value
  | Atomic_load { dst; base; _ } -> add dst; add base
  | Atomic_store { base; value; _ } -> add base; addv value
  | Cmpxchg { dst; ok; base; expected; new_value; _ } ->
      add dst; (match ok with Some o -> add o | None -> ()); add base;
      addv expected; addv new_value
  | Atomic_rmw { dst; base; value; _ } -> add dst; add base; addv value
  | Borrow { dst; src; _ } -> add dst; add src
  | Move_inst r -> add r
  | Release r -> add r
  | Assign { dst; src; _ } -> add dst; addv src
  | Op { dst; a; b; c; _ } ->
      add dst; addv a;
      Option.iter addv b; Option.iter addv c
  | Ptr_add { dst; base; off; _ } -> add dst; add base; addv off
  | Br { cond; _ } -> add cond
  | Br_null { reg; _ } -> add reg
  | Call { dst; args; _ } ->
      (match dst with Some d -> add d | None -> ());
      List.iter (fun a -> addv a.aval) args
  | Call_indirect { dst; fn; args; _ } ->
      (match dst with Some d -> add d | None -> ());
      addv fn; List.iter (fun a -> addv a.aval) args
  | Try_op { dst; src; _ } -> add dst; add src
  | Try_bare src -> add src
  | Return (Some v) -> addv v
  | Return None -> ()
  | Panic v -> addv v
  | Panic_msg { code; msg; len; _ } ->
      addv code; Option.iter addv msg; Option.iter addv len
  | Raw_cast { dst; src; _ } | Assume_safe { dst; src; _ } | Assume_borrow { dst; src; _ } ->
      add dst; add src
  | Transfer { container; value_reg; _ } -> add container; add value_reg
  | Memcpy { dst; src; n; _ } | Memmove { dst; src; n; _ } ->
      addv dst; addv src; addv n
  | Memset { dst; val_byte; n; _ } -> addv dst; addv val_byte; addv n
  | Rdtsc dst -> add dst
  | Va_op { operands; _ } -> List.iter add operands
  | Fence _ | Jmp _ | Early_return | Label _ | Native _ -> ()

let emit_function m fsig texts =
  let (lo, hi) = func_range m fsig in
  let regs = ref [] in
  List.iter (fun p -> if not (List.mem p.pname !regs) then regs := p.pname :: !regs) fsig.params;
  for i = lo to hi - 1 do
    collect_regs_in_inst regs m.insts.(i)
  done;
  let regs = List.rev !regs in
  (* pre-allocate slots: params, then every collected register, then
     fallible status slots *)
  let slots : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let next_slot = ref 0 in
  let alloc_slot name =
    if not (Hashtbl.mem slots name) then begin
      next_slot := !next_slot + 8;
      Hashtbl.replace slots name (- !next_slot)
    end
  in
  List.iter alloc_slot regs;
  for i = lo to hi - 1 do
    match m.insts.(i).body with
    | Call { dst = Some d; func; _ } ->
        (match find_sig m func with
         | Some cs when cs.return_fallible -> alloc_slot (status_slot_name d)
         | _ -> ())
    | _ -> ()
  done;
  let frame_size =
    let raw = !next_slot in
    max 16 (((raw + 15) / 16) * 16)
  in
  (* per-register type inference for alias-op signedness (div/rem/
     gt/lt/shr follow the lhs type, as in sci's interpreter) *)
  let reg_ty : (string, prim_type) Hashtbl.t = Hashtbl.create 32 in
  let fallible_payload : (string, prim_type) Hashtbl.t = Hashtbl.create 8 in
  let set_ty n t = Hashtbl.replace reg_ty n t in
  let ty_of_reg n =
    match Hashtbl.find_opt reg_ty n with Some t -> t | None -> I64
  in
  let value_ty_of = function
    | Reg r -> ty_of_reg r
    | Const_ref _ | Text_lit _ -> Ptr
    | Float_lit _ -> F64
    | Imm _ | Imm_u _ -> I64
  in
  List.iter (fun prm -> set_ty prm.pname prm.pty) fsig.params;
  for i = lo to hi - 1 do
    match m.insts.(i).body with
    | Alloc { dst; _ } -> set_ty dst Ptr
    | Load { dst; ty; _ } -> set_ty dst ty
    | Atomic_load { dst; ty; _ } -> set_ty dst ty
    | Cmpxchg { dst; ok; ty; _ } ->
        set_ty dst (match ty with Some t -> t | None -> U64);
        (match ok with Some o -> set_ty o I1 | None -> ())
    | Atomic_rmw { dst; ty; _ } ->
        set_ty dst (match ty with Some t -> t | None -> U64)
    | Borrow { dst; src; _ } ->
        set_ty dst (if find_const m src <> None then Ptr else ty_of_reg src)
    | Assign { dst; src } -> set_ty dst (value_ty_of src)
    | Op { dst; op; a; target_ty; _ } ->
        let rt =
          if op_is_float op && not (op_is_compare op) then
            (match op with
             | Op_fptrunc -> F32
             | Op_fpext -> F64
             | Op_sitofp | Op_uitofp ->
                 (match target_ty with Some t -> t | None -> F64)
             | Op_fptosi -> I64
             | Op_bitcast -> (match target_ty with Some t -> t | None -> value_ty_of a)
             | _ -> F64)
          else if op_is_compare op then I1
          else if op_is_conversion op then
            (match target_ty with Some t -> t | None -> value_ty_of a)
          else value_ty_of a
        in
        set_ty dst rt
    | Ptr_add { dst; _ } -> set_ty dst Ptr
    | Call { dst = Some d; func; _ } ->
        (match find_sig m func with
         | Some cs ->
             set_ty d cs.return_ty;
             if cs.return_fallible then
               Hashtbl.replace fallible_payload d cs.return_ty
         | None -> set_ty d I64)
    | Call_indirect { dst = Some d; _ } -> set_ty d I64
    | Try_op { dst; src; _ } ->
        set_ty dst
          (match Hashtbl.find_opt fallible_payload src with
           | Some t -> t
           | None -> I64)
    | Raw_cast { dst; _ } | Assume_safe { dst; _ } | Assume_borrow { dst; _ } ->
        set_ty dst Ptr
    | _ -> ()
  done;
  let buf = Buffer.create 4096 in
  let ctx =
    { buf; fsig; slots; reg_ty; texts; fallible_regs = Hashtbl.create 8; tmp_counter = 0 }
  in
  let label = fn_label fsig in
  emit ctx (Printf.sprintf "    .globl %s" label);
  emit ctx (Printf.sprintf "    .type %s, @function" label);
  emit ctx (Printf.sprintf "%s:" label);
  emit ctx "    push rbp";
  emit ctx "    mov rbp, rsp";
  emit ctx (Printf.sprintf "    sub rsp, %d" frame_size);
  List.iteri
    (fun i p ->
       if i < 6 then store_op ctx arg_regs.(i) p.pname
       else begin
         emit ctx (Printf.sprintf "    mov rax, [rbp + %d]" (16 + (i - 6) * 8));
         store_op ctx "rax" p.pname
       end)
    fsig.params;
  for i = lo to hi - 1 do
    let inst = m.insts.(i) in
    (match inst.body with
     | Alloc { dst; size; stack = false } ->
         (* heap layout: [size:8][payload] -- header lets the
            sa_mem_realloc builtin recover the old block size *)
         load_op ctx "r8" size;
         emit ctx "    mov rcx, [rip + sa_heap_cursor]";
         emit ctx "    mov rdx, rcx";
         emit ctx "    add rdx, r8";
         emit ctx "    add rdx, 23";
         emit ctx "    and rdx, -16";
         let l_fail = fresh_label ctx "alloc_fail" in
         emit ctx "    cmp rdx, 16777216";
         emit ctx (Printf.sprintf "    ja %s" l_fail);
         emit ctx "    mov [rip + sa_heap_cursor], rdx";
         emit ctx "    lea rax, [rip + sa_heap]";
         emit ctx "    add rax, rcx";
         emit ctx "    mov [rax], r8";
         emit ctx "    add rax, 8";
         store_op ctx "rax" dst;
         let l_done = fresh_label ctx "alloc_done" in
         emit ctx (Printf.sprintf "    jmp %s" l_done);
         emit ctx (Printf.sprintf "%s:" l_fail);
         emit ctx "    mov edi, 235";
         emit ctx "    mov eax, 60";
         emit ctx "    syscall";
         emit ctx (Printf.sprintf "%s:" l_done)
     | Alloc { dst; size; stack = true } ->
         (match size with
          | Imm n | Imm_u n ->
              let sz = ((Int64.to_int n + 15) / 16) * 16 in
              emit ctx (Printf.sprintf "    sub rsp, %d" (max 8 sz));
              emit ctx "    mov rax, rsp";
              store_op ctx "rax" dst
          | _ ->
              load_op ctx "rax" size;
              emit ctx "    add rax, 15";
              emit ctx "    and rax, -16";
              emit ctx "    test rax, rax";
              let l_nz = fresh_label ctx "stk_nz" in
              emit ctx (Printf.sprintf "    jnz %s" l_nz);
              emit ctx "    mov eax, 16";
              emit ctx (Printf.sprintf "%s:" l_nz);
              emit ctx "    sub rsp, rax";
              emit ctx "    mov rax, rsp";
              store_op ctx "rax" dst)
     | Load { dst; base; offset; ty; is_take = _ } ->
         emit_load ctx dst ty base offset
     | Store { base; offset; value; ty } -> emit_store ctx base offset value ty
     | Atomic_load { dst; base; offset; ty; ordering = _ } ->
         emit_load ctx dst ty base offset
     | Atomic_store { base; offset; value; ordering = _; ty } ->
         emit_store ctx base offset value ty
     | Cmpxchg { dst; ok; base; offset; expected; new_value; ty; _ } ->
         let cty = match ty with Some t -> t | None -> U64 in
         load_op ctx "rdi" (Reg base);
         let addr = mem_ref "rdi" offset in
         (match cty with
          | U32 -> emit ctx (Printf.sprintf "    mov eax, %s" addr)
          | I32 -> emit ctx (Printf.sprintf "    movsxd rax, %s" addr)
          | I64 | U64 | Ptr | Blob_handle ->
              emit ctx (Printf.sprintf "    mov rax, %s" addr)
          | _ -> emit ctx (Printf.sprintf "    movzx rax, %s %s" (width_suffix cty) addr));
         load_op ctx "rcx" expected;
         emit ctx "    cmp rax, rcx";
         let l_ok = fresh_label ctx "cmpxchg_ok" in
         let l_done = fresh_label ctx "cmpxchg_done" in
         emit ctx (Printf.sprintf "    je %s" l_ok);
         (match ok with
          | Some o ->
              emit ctx "    xor edx, edx";
              store_op ctx "rdx" o
          | None -> ());
         emit ctx (Printf.sprintf "    jmp %s" l_done);
         emit ctx (Printf.sprintf "%s:" l_ok);
         load_op ctx "rdx" new_value;
         (match cty with
          | I1 | I8 | U8 -> emit ctx (Printf.sprintf "    mov %s, dl" addr)
          | I16 | U16 -> emit ctx (Printf.sprintf "    mov %s, dx" addr)
          | I32 | U32 -> emit ctx (Printf.sprintf "    mov %s, edx" addr)
          | _ -> emit ctx (Printf.sprintf "    mov %s, rdx" addr));
         (match ok with
          | Some o ->
              emit ctx "    mov edx, 1";
              store_op ctx "rdx" o
          | None -> ());
         emit ctx (Printf.sprintf "%s:" l_done);
         store_op ctx "rax" dst
     | Atomic_rmw { dst; base; offset; value; rmw_op; _ } ->
         load_op ctx "rdi" (Reg base);
         emit ctx (Printf.sprintf "    mov rax, %s" (mem_ref "rdi" offset));
         load_op ctx "rcx" value;
         (match rmw_op with
          | Rmw_add -> emit ctx "    mov rdx, rax"; emit ctx "    add rdx, rcx"
          | Rmw_sub -> emit ctx "    mov rdx, rax"; emit ctx "    sub rdx, rcx"
          | Rmw_and -> emit ctx "    mov rdx, rax"; emit ctx "    and rdx, rcx"
          | Rmw_or -> emit ctx "    mov rdx, rax"; emit ctx "    or rdx, rcx"
          | Rmw_xor -> emit ctx "    mov rdx, rax"; emit ctx "    xor rdx, rcx"
          | Rmw_xchg -> emit ctx "    mov rdx, rcx"
          | Rmw_min ->
              emit ctx "    cmp rax, rcx";
              emit ctx "    cmovl rdx, rax";
              emit ctx "    cmovge rdx, rcx"
          | Rmw_max ->
              emit ctx "    cmp rax, rcx";
              emit ctx "    cmovg rdx, rax";
              emit ctx "    cmovle rdx, rcx"
          | Rmw_umin ->
              emit ctx "    cmp rax, rcx";
              emit ctx "    cmovb rdx, rax";
              emit ctx "    cmovae rdx, rcx"
          | Rmw_umax ->
              emit ctx "    cmp rax, rcx";
              emit ctx "    cmova rdx, rax";
              emit ctx "    cmovbe rdx, rcx");
         emit ctx (Printf.sprintf "    mov %s, rdx" (mem_ref "rdi" offset));
         store_op ctx "rax" dst
     | Fence _ -> emit ctx "    mfence"
     | Borrow { dst; src; _ } ->
         if find_const m src <> None then begin
           emit ctx (Printf.sprintf "    lea rax, [rip + sa_const_%s]" (sanitize src));
           store_op ctx "rax" dst
         end
         else begin
           load_op ctx "rax" (Reg src);
           store_op ctx "rax" dst
         end
     | Move_inst _ | Release _ -> ()
     | Assign { dst; src } ->
         load_op ctx "rax" src;
         store_op ctx "rax" dst
     | Op { dst; op; a; b; c; target_ty } ->
         emit_op ctx dst op a b c target_ty
     | Ptr_add { dst; base; off } ->
         load_op ctx "rax" (Reg base);
         load_op ctx "rcx" off;
         emit ctx "    add rax, rcx";
         store_op ctx "rax" dst
     | Jmp l -> emit ctx (Printf.sprintf "    jmp %s" (local_label ctx l))
     | Br { cond; then_label; else_label } ->
         load_op ctx "rax" (Reg cond);
         emit ctx "    test rax, rax";
         emit ctx (Printf.sprintf "    jne %s" (local_label ctx then_label));
         emit ctx (Printf.sprintf "    jmp %s" (local_label ctx else_label))
     | Br_null { reg; null_label; notnull_label } ->
         load_op ctx "rax" (Reg reg);
         emit ctx "    test rax, rax";
         emit ctx (Printf.sprintf "    je %s" (local_label ctx null_label));
         emit ctx (Printf.sprintf "    jmp %s" (local_label ctx notnull_label))
     | Call { dst; func; args } ->
         let callee = find_sig m func in
         let (fallible, ret_ty) =
           match callee with
           | Some cs -> (cs.return_fallible, cs.return_ty)
           | None -> (false, I64)
         in
         let target_label =
           match find_sig m func with
           | Some cs when has_body cs -> fn_label cs
           | _ -> sanitize func
         in
         emit_call ctx ~dst ~target_label ~args ~fallible ~ret_ty
     | Call_indirect { dst; fn; args; _ } ->
         let n = List.length args in
         let extra = max 0 (n - 6) in
         emit_push_stack_args ctx args;
         List.iteri
           (fun i a -> if i < 6 then load_op ctx arg_regs.(i) a.aval)
           args;
         load_op ctx "rax" fn;
         emit ctx "    call rax";
         if extra > 0 then emit ctx (Printf.sprintf "    add rsp, %d" (8 * extra));
         (match dst with Some d -> store_op ctx "rax" d | None -> ())
     | Try_bare src ->
         (* status slot of a bare-? register: reuse the Try_op shape
            with dst = src itself only for the status test; the value
            slot is left untouched *)
         let l_ok = fresh_label ctx "trybare_ok" in
         emit ctx (Printf.sprintf "    cmp qword ptr %s, 0" (slot_op ctx (status_slot_name src)));
         emit ctx (Printf.sprintf "    je %s" l_ok);
         emit ctx (Printf.sprintf "    mov rax, %s" (slot_op ctx (status_slot_name src)));
         emit ctx (Printf.sprintf "    mov rdx, %s" (slot_op ctx src));
         emit ctx (Printf.sprintf "    jmp %s" (ret_label ctx));
         emit ctx (Printf.sprintf "%s:" l_ok)
     | Try_op { dst; src } ->
         let l_ok = fresh_label ctx "try_ok" in
         emit ctx (Printf.sprintf "    cmp qword ptr %s, 0" (slot_op ctx (status_slot_name src)));
         emit ctx (Printf.sprintf "    je %s" l_ok);
         emit ctx (Printf.sprintf "    mov rax, %s" (slot_op ctx (status_slot_name src)));
         emit ctx (Printf.sprintf "    mov rdx, %s" (slot_op ctx src));
         emit ctx (Printf.sprintf "    jmp %s" (ret_label ctx));
         emit ctx (Printf.sprintf "%s:" l_ok);
         load_op ctx "rax" (Reg src);
         store_op ctx "rax" dst
     | Early_return -> emit ctx (Printf.sprintf "    jmp %s" (ret_label ctx))
     | Panic code ->
         load_op ctx "rax" code;
         emit ctx "    add rax, 128";
         emit ctx "    mov edi, eax";
         emit ctx "    mov eax, 60";
         emit ctx "    syscall";
         emit ctx "    ud2"
     | Panic_msg { code; msg; len } ->
         load_op ctx "r8" code;
         emit ctx "    add r8, 128";
         (match (msg, len) with
          | Some mv, Some lv ->
              load_op ctx "rsi" mv;
              load_op ctx "rdx" lv;
              emit ctx "    mov edi, 2";
              emit ctx "    mov eax, 1";
              emit ctx "    syscall"
          | _ -> ());
         emit ctx "    mov edi, r8d";
         emit ctx "    mov eax, 60";
         emit ctx "    syscall";
         emit ctx "    ud2"
     | Return v ->
         if fsig.return_fallible then begin
           (match v with
            | None ->
                emit ctx "    xor eax, eax";
                emit ctx "    xor edx, edx"
            | Some (Reg r) when Hashtbl.mem ctx.fallible_regs r ->
                emit ctx (Printf.sprintf "    mov rax, %s" (slot_op ctx (status_slot_name r)));
                emit ctx (Printf.sprintf "    mov rdx, %s" (slot_op ctx r))
            | Some vv ->
                load_op ctx "rdx" vv;
                emit ctx "    xor eax, eax")
         end
         else begin
           (match v with
            | None -> ()
            | Some vv ->
                if is_float fsig.return_ty then begin
                  load_op ctx "rax" vv;
                  emit ctx "    movq xmm0, rax"
                end
                else load_op ctx "rax" vv)
         end;
         emit ctx (Printf.sprintf "    jmp %s" (ret_label ctx))
     | Raw_cast { dst; src } | Assume_safe { dst; src } | Assume_borrow { dst; src; _ } ->
         load_op ctx "rax" (Reg src);
         store_op ctx "rax" dst
     | Transfer _ -> ()
     | Memcpy { dst; src; n } | Memmove { dst; src; n } ->
         load_op ctx "rdi" dst;
         load_op ctx "rsi" src;
         load_op ctx "rcx" n;
         let l_fwd = fresh_label ctx "mem_fwd" in
         let l_done = fresh_label ctx "mem_done" in
         emit ctx "    cmp rdi, rsi";
         emit ctx (Printf.sprintf "    jbe %s" l_fwd);
         emit ctx "    lea rax, [rsi + rcx]";
         emit ctx "    cmp rdi, rax";
         emit ctx (Printf.sprintf "    jae %s" l_fwd);
         emit ctx "    std";
         emit ctx "    lea rdi, [rdi + rcx - 1]";
         emit ctx "    lea rsi, [rsi + rcx - 1]";
         emit ctx "    rep movsb";
         emit ctx "    cld";
         emit ctx (Printf.sprintf "    jmp %s" l_done);
         emit ctx (Printf.sprintf "%s:" l_fwd);
         emit ctx "    cld";
         emit ctx "    rep movsb";
         emit ctx (Printf.sprintf "%s:" l_done)
     | Memset { dst; val_byte; n } ->
         load_op ctx "rdi" dst;
         load_op ctx "rax" val_byte;
         load_op ctx "rcx" n;
         emit ctx "    cld";
         emit ctx "    rep stosb"
     | Rdtsc dst ->
         emit ctx "    rdtsc";
         emit ctx "    shl rdx, 32";
         emit ctx "    or rax, rdx";
         store_op ctx "rax" dst
     | Va_op _ -> emit_error "va_* instructions are not supported by the asm emitter"
     | Label l -> emit ctx (Printf.sprintf "%s:" (local_label ctx l))
     | Native text ->
         emit ctx (Printf.sprintf "    # native escape dropped by asm backend: %s" text))
  done;
  emit ctx (Printf.sprintf "%s:" (ret_label ctx));
  emit ctx "    leave";
  emit ctx "    ret";
  Buffer.contents buf

let builtin_externs =
  [ "sa_print_bytes"; "sys_print"; "sys_exit"; "sys_argc"; "sys_argv";
    "sa_mem_free"; "sa_mem_realloc"; "memcpy"; "memset"; "memmove";
    "memcmp"; "strlen"; "sa_math_floor"; "sa_math_ceil"; "sa_math_sqrt";
    "malloc"; "free"; "realloc"; "mmap"; "munmap"; "mprotect";
    "sa_math_sin"; "sa_math_cos"; "sa_math_pow"; "sa_math_random";
    "sa_fmt_i64"; "sa_fmt_u64"; "sa_fmt_bool"; "sa_fmt_bytes";
    "sa_fmt_buffer_data"; "sa_fmt_buffer_len"; "sa_fmt_buffer_free";
    "sa_fmt_i64_into"; "sa_fmt_u64_into"; "sa_fmt_bool_into"; "sa_fmt_bytes_into";
    "sa_fmt_f64"; "sa_fmt_f64_into";
    "sa_fmt_f64_shortest"; "sa_fmt_f64_shortest_into";
    "fd_open"; "fd_read"; "fd_close"; "signal";
    "sqlite3_prepare"; "sqlite3_step"; "sqlite3_finalize";
    "dlopen"; "dlsym"; "dlclose";
    "npm_totalmem"; "npm_parallelism"; "npm_isabs"; "npm_ns_isabs";
    "npm_iseq"; "npm_ns_iseq";
    "ee_new"; "ee_max_listeners"; "ee_on"; "ee_emit";
    "sa_js_make_callback"; "sa_js_callback_poll"; "sa_js_value_release";
    "os_user_info"; "ui_username";
    "hash_new"; "hash_update"; "hash_digest"; "buf_length";
    "pthread_spawn"; "sa_pthread_join"; "pthread_drop";
    "sa_task_spawn"; "sa_task_join"; "sa_task_yield"; "sa_task_sleep_ms";
    "sa_chan_make"; "sa_chan_send"; "sa_chan_recv"; "sa_chan_select"; "sa_chan_close";
    "sa_sync_mutex_new"; "sa_sync_mutex_lock"; "sa_sync_mutex_unlock";
    "sa_sync_waitgroup_new"; "sa_sync_waitgroup_add"; "sa_sync_waitgroup_done";
    "sa_sync_waitgroup_wait";
    "sa_coop_take_result"; "sa_coop_finish"; "sa_coop_run_main";
    "sa_global_u64_add"; "sa_global_u64_get";
    "sa_std_compress_supported"; "sa_std_compress_encode"; "sa_std_compress_decode";
    "sa_std_compress_buffer_data"; "sa_std_compress_buffer_len"; "sa_std_compress_buffer_free";
    "sa_std_multipart_parse"; "sa_std_multipart_free"; "sa_std_multipart_count";
    "sa_std_multipart_part_name"; "sa_std_multipart_part_filename";
    "sa_std_multipart_part_content_type"; "sa_std_multipart_part_header"; "sa_std_multipart_part_body";
    "sa_std_multipart_builder_new"; "sa_std_multipart_builder_free";
    "sa_std_multipart_builder_add_field"; "sa_std_multipart_builder_add_file";
    "sa_std_multipart_builder_boundary"; "sa_std_multipart_builder_content_type";
    "sa_std_multipart_builder_finish"; "sa_std_multipart_buffer_data";
    "sa_std_multipart_buffer_len"; "sa_std_multipart_buffer_free";
    "sa_http_client_new"; "sa_http_client_req_new"; "sa_http_client_req_add_header";
    "sa_http_client_req_set_body"; "sa_http_client_req_send"; "sa_http_client_resp_status";
    "sa_http_client_resp_body_reader"; "sa_http_client_resp_read_chunk";
    "sa_http_client_resp_body_ptr"; "sa_http_client_resp_body_len"; "sa_http_client_resp_get_header";
    "sa_http_client_resp_free"; "sa_http_client_body_reader_free";
    "sa_http_client_req_free"; "sa_http_client_free";
    "sa_http_server_new"; "sa_http_server_start"; "sa_http_server_accept";
    "sa_http_server_req_get_method"; "sa_http_server_req_get_path";
    "sa_http_server_req_get_header"; "sa_http_server_req_get_body"; "sa_http_server_req_free";
    "sa_http_server_resp_stream_new"; "sa_http_server_resp_new"; "sa_http_server_resp_send";
    "sa_http_server_resp_set_content_type"; "sa_http_server_resp_free";
    "sa_http_server_resp_stream_write"; "sa_http_server_resp_stream_flush";
    "sa_http_server_resp_stream_end"; "sa_http_server_resp_stream_free"; "sa_http_server_free";
    "sa_io_stdin"; "sa_io_stdout"; "sa_io_stderr"; "sa_io_write"; "sa_io_write_all";
    "sa_io_read"; "sa_io_read_exact"; "sa_io_read_line";
    "sa_io_buffer_data"; "sa_io_buffer_len"; "sa_io_buffer_free";
    "sa_io_close"; "sa_io_flush"; "sa_io_writev_all"; "sa_io_writev_pairs" ]

let emit_builtins m buf =
  let defined name =
    List.exists (fun s -> s.fname = name && has_body s) m.sigs
  in
  let declared name =
    List.exists (fun s -> s.fname = name) m.sigs
  in
  let called name =
    let found = ref false in
    Array.iter
      (fun inst ->
         match inst.body with
         | Call { func; dst = _; args = _ } -> if func = name then found := true
         | _ -> ())
      m.insts;
    !found
  in
  let has_main = List.exists (fun s -> s.fname = "main" && has_body s) m.sigs in
  let b = buf in
  let e s = Buffer.add_string b s; Buffer.add_char b '\n' in
  if has_main then begin
    e "    .globl _start";
    e "_start:";
    e "    mov rax, [rsp]";
    e "    mov [rip + sa_argc], rax";
    e "    lea rax, [rsp + 8]";
    e "    mov [rip + sa_argv], rax";
    let main_label =
      match List.find_opt (fun s -> s.fname = "main" && has_body s) m.sigs with
      | Some fs -> fn_label fs
      | None -> "main"
    in
    e (Printf.sprintf "    call %s" main_label);
    e "    mov edi, eax";
    e "    mov eax, 60";
    e "    syscall"
  end;
  if declared "sa_print_bytes" && not (defined "sa_print_bytes") then begin
    e "sa_print_bytes:";
    e "    mov rdx, rsi";
    e "    mov rsi, rdi";
    e "    mov edi, 1";
    e "    mov eax, 1";
    e "    syscall";
    e "    ret"
  end;
  if (declared "sys_print" || called "sys_print") && not (defined "sys_print") && not (declared "sa_print_bytes") then begin
    e "sys_print:";
    e "    mov rdx, rsi";
    e "    mov rsi, rdi";
    e "    mov edi, 1";
    e "    mov eax, 1";
    e "    syscall";
    e "    ret"
  end;
  if (declared "sys_exit" || called "sys_exit") && not (defined "sys_exit") then begin
    e "sys_exit:";
    e "    mov edi, edi";
    e "    mov eax, 60";
    e "    syscall";
    e "    ud2"
  end;
  if (declared "sys_argc" || called "sys_argc") && not (defined "sys_argc") then begin
    e "sys_argc:";
    e "    mov rax, [rip + sa_argc]";
    e "    ret"
  end;
  if (declared "sys_argv" || called "sys_argv") && not (defined "sys_argv") then begin
    e "sys_argv:";
    e "    cmp rdi, [rip + sa_argc]";
    e "    jae .Lsa_argv_null";
    e "    mov rax, [rip + sa_argv]";
    e "    mov rax, [rax + rdi*8]";
    e "    ret";
    e ".Lsa_argv_null:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_mem_free" && not (defined "sa_mem_free") then begin
    e "sa_mem_free:";
    e "    ret"
  end;
  if declared "sa_mem_realloc" && not (defined "sa_mem_realloc") then begin
    e "sa_mem_realloc:";
    e "    jmp .Lsa_realloc_impl"
  end;
  if (declared "sa_mem_realloc" || declared "realloc") then begin
    e ".Lsa_realloc_impl:";
    e "    test rdi, rdi";
    e "    jz .Lsa_realloc_alloc";
    e "    mov rcx, [rdi-8]";
    e "    cmp rcx, 16777216";
    e "    ja .Lsa_realloc_alloc";
    e "    mov r8, rcx";
    e "    jmp .Lsa_realloc_go";
    e ".Lsa_realloc_alloc:";
    e "    xor r8d, r8d";
    e ".Lsa_realloc_go:";
    e "    mov r9, rsi";
    e "    mov rcx, [rip + sa_heap_cursor]";
    e "    mov rdx, rcx";
    e "    add rdx, r9";
    e "    add rdx, 23";
    e "    and rdx, -16";
    e "    cmp rdx, 16777216";
    e "    ja .Lsa_realloc_fail";
    e "    mov [rip + sa_heap_cursor], rdx";
    e "    lea rax, [rip + sa_heap]";
    e "    add rax, rcx";
    e "    mov [rax], r9";
    e "    lea r10, [rax+8]";
    e "    test r8, r8";
    e "    jz .Lsa_realloc_done";
    e "    cmp r8, r9";
    e "    cmova r8, r9";
    e "    mov rsi, rdi";
    e "    mov rdi, r10";
    e "    mov rcx, r8";
    e "    cld";
    e "    rep movsb";
    e ".Lsa_realloc_done:";
    e "    mov rax, r10";
    e "    ret";
    e ".Lsa_realloc_fail:";
    e "    mov edi, 40";
    e "    mov eax, 60";
    e "    syscall";
    e "    ud2"
  end;
  if declared "memcpy" && not (defined "memcpy") then begin
    e "memcpy:";
    e "    mov rax, rdi";
    e "    mov rcx, rdx";
    e "    cld";
    e "    rep movsb";
    e "    ret"
  end;
  if declared "memmove" && not (defined "memmove") then begin
    e "memmove:";
    e "    mov rax, rdi";
    e "    mov rcx, rdx";
    e "    cmp rdi, rsi";
    e "    jbe .Lmemmove_fwd";
    e "    lea r8, [rsi+rcx]";
    e "    cmp rdi, r8";
    e "    jae .Lmemmove_fwd";
    e "    std";
    e "    lea rdi, [rdi+rcx-1]";
    e "    lea rsi, [rsi+rcx-1]";
    e "    rep movsb";
    e "    cld";
    e "    ret";
    e ".Lmemmove_fwd:";
    e "    cld";
    e "    rep movsb";
    e "    ret"
  end;
  if declared "memset" && not (defined "memset") then begin
    e "memset:";
    e "    mov r8, rdi";
    e "    mov eax, esi";
    e "    mov rcx, rdx";
    e "    cld";
    e "    rep stosb";
    e "    mov rax, r8";
    e "    ret"
  end;
  if declared "memcmp" && not (defined "memcmp") then begin
    e "memcmp:";
    e "    xor ecx, ecx";
    e ".Lmemcmp_top:";
    e "    cmp rcx, rdx";
    e "    jae .Lmemcmp_eq";
    e "    movzx eax, byte ptr [rdi+rcx]";
    e "    movzx r8d, byte ptr [rsi+rcx]";
    e "    cmp rax, r8";
    e "    jne .Lmemcmp_ne";
    e "    inc rcx";
    e "    jmp .Lmemcmp_top";
    e ".Lmemcmp_eq:";
    e "    xor eax, eax";
    e "    ret";
    e ".Lmemcmp_ne:";
    e "    sub rax, r8";
    e "    movsxd rax, eax";
    e "    ret"
  end;
  if declared "strlen" && not (defined "strlen") then begin
    e "strlen:";
    e "    xor eax, eax";
    e ".Lstrlen_top:";
    e "    cmp byte ptr [rdi+rax], 0";
    e "    je .Lstrlen_done";
    e "    inc rax";
    e "    jmp .Lstrlen_top";
    e ".Lstrlen_done:";
    e "    ret"
  end;
  if declared "sa_math_floor" && not (defined "sa_math_floor") then begin
    e "sa_math_floor:";
    e "    movq xmm0, rdi";
    e "    roundsd xmm0, xmm0, 1";
    e "    ret"
  end;
  if declared "sa_math_ceil" && not (defined "sa_math_ceil") then begin
    e "sa_math_ceil:";
    e "    movq xmm0, rdi";
    e "    roundsd xmm0, xmm0, 2";
    e "    ret"
  end;
  if declared "sa_math_sqrt" && not (defined "sa_math_sqrt") then begin
    e "sa_math_sqrt:";
    e "    movq xmm0, rdi";
    e "    sqrtsd xmm0, xmm0";
    e "    ret"
  end;
  if declared "malloc" && not (defined "malloc") then begin
    e "malloc:";
    e "    mov r8, rdi";
    e "    mov rcx, [rip + sa_heap_cursor]";
    e "    mov rdx, rcx";
    e "    add rdx, r8";
    e "    add rdx, 23";
    e "    and rdx, -16";
    e "    cmp rdx, 16777216";
    e "    ja .Lmalloc_fail";
    e "    mov [rip + sa_heap_cursor], rdx";
    e "    lea rax, [rip + sa_heap]";
    e "    add rax, rcx";
    e "    mov [rax], r8";
    e "    add rax, 8";
    e "    ret";
    e ".Lmalloc_fail:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "free" && not (defined "free") then begin
    e "free:";
    e "    ret"
  end;
  if declared "realloc" && not (defined "realloc") then begin
    e "realloc:";
    e "    jmp .Lsa_realloc_impl"
  end;
  if declared "mmap" && not (defined "mmap") then begin
    let demo_form =
      match List.find_opt (fun s -> s.fname = "mmap") m.sigs with
      | Some fs -> List.length fs.params <= 2
      | None -> false
    in
    if demo_form then begin
      e "mmap:";
      e "    lea rax, [rip + sa_compat_page]";
      e "    ret"
    end
    else begin
      e "mmap:";
      e "    mov r10, rcx";
      e "    mov eax, 9";
      e "    syscall";
      e "    ret"
    end
  end;
  if declared "munmap" && not (defined "munmap") then begin
    (* canned compat: unmapping is a no-op in both bump-allocator
       and compat-page worlds; growvec's reserve/release cycles
       only need the status code *)
    e "munmap:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "mprotect" && not (defined "mprotect") then begin
    e "mprotect:";
    e "    mov eax, 10";
    e "    syscall";
    e "    ret"
  end;
  if declared "sa_math_sin" && not (defined "sa_math_sin") then begin
    e "sa_math_sin:";
    e "    movq xmm0, rdi";
    e "    sub rsp, 8";
    e "    movq [rsp], xmm0";
    e "    fld qword ptr [rsp]";
    e "    fsin";
    e "    fstp qword ptr [rsp]";
    e "    movq xmm0, [rsp]";
    e "    add rsp, 8";
    e "    ret"
  end;
  if declared "sa_math_cos" && not (defined "sa_math_cos") then begin
    e "sa_math_cos:";
    e "    movq xmm0, rdi";
    e "    sub rsp, 8";
    e "    movq [rsp], xmm0";
    e "    fld qword ptr [rsp]";
    e "    fcos";
    e "    fstp qword ptr [rsp]";
    e "    movq xmm0, [rsp]";
    e "    add rsp, 8";
    e "    ret"
  end;
  if declared "sa_math_pow" && not (defined "sa_math_pow") then begin
    e "sa_math_pow:";
    e "    sub rsp, 16";
    e "    movq [rsp], rdi";
    e "    movq [rsp+8], rsi";
    e "    fldln2";
    e "    fld qword ptr [rsp]";
    e "    fyl2x";
    e "    fld qword ptr [rsp+8]";
    e "    fmulp";
    e "    fldln2";
    e "    fdivrp";
    e "    f2xm1";
    e "    fld1";
    e "    faddp";
    e "    fstp qword ptr [rsp]";
    e "    movq xmm0, [rsp]";
    e "    add rsp, 16";
    e "    ret"
  end;
  if declared "sa_math_random" && not (defined "sa_math_random") then begin
    e "sa_math_random:";
    e "    mov rax, [rip + sa_rand_state]";
    e "    mov rcx, 6364136223846793005";
    e "    imul rax, rcx";
    e "    add rax, 1";
    e "    mov [rip + sa_rand_state], rax";
    e "    shr rax, 11";
    e "    cvtsi2sd xmm0, rax";
    e "    mulsd xmm0, [rip + sa_f64_2m53]";
    e "    ret"
  end;
  (* ---- sa_fmt_* buffer trio (descriptor: [len][cap][bytes]) ---- *)
  if declared "sa_fmt_buffer_data" && not (defined "sa_fmt_buffer_data") then begin
    e "sa_fmt_buffer_data:";
    e "    lea rax, [rdi+16]";
    e "    ret"
  end;
  if declared "sa_fmt_buffer_len" && not (defined "sa_fmt_buffer_len") then begin
    e "sa_fmt_buffer_len:";
    e "    mov rax, [rdi]";
    e "    ret"
  end;
  if declared "sa_fmt_buffer_free" && not (defined "sa_fmt_buffer_free") then begin
    e "sa_fmt_buffer_free:";
    e "    xor eax, eax";
    e "    ret"
  end;
  (* shared core needs at least one fmt entry declared *)
  if List.exists (fun n -> declared n && not (defined n))
       [ "sa_fmt_i64"; "sa_fmt_u64"; "sa_fmt_bool"; "sa_fmt_bytes";
         "sa_fmt_i64_into"; "sa_fmt_u64_into"; "sa_fmt_bool_into"; "sa_fmt_bytes_into";
    "sa_fmt_f64"; "sa_fmt_f64_into";
    "sa_fmt_f64_shortest"; "sa_fmt_f64_shortest_into";
    "fd_open"; "fd_read"; "fd_close"; "signal";
    "sqlite3_prepare"; "sqlite3_step"; "sqlite3_finalize";
    "dlopen"; "dlsym"; "dlclose";
    "npm_totalmem"; "npm_parallelism"; "npm_isabs"; "npm_ns_isabs";
    "npm_iseq"; "npm_ns_iseq";
    "ee_new"; "ee_max_listeners"; "ee_on"; "ee_emit";
    "sa_js_make_callback"; "sa_js_callback_poll"; "sa_js_value_release";
    "os_user_info"; "ui_username";
    "hash_new"; "hash_update"; "hash_digest"; "buf_length";
    "pthread_spawn"; "sa_pthread_join"; "pthread_drop" ]
  then begin
    e ".Lsa_fmt_finish:";
    e "    mov r8, r11";
    e "    mov rcx, [rip + sa_heap_cursor]";
    e "    mov rdx, rcx";
    e "    add rdx, r8";
    e "    add rdx, 39";
    e "    and rdx, -16";
    e "    cmp rdx, 16777216";
    e "    ja .Lsa_fmt_fail";
    e "    mov [rip + sa_heap_cursor], rdx";
    e "    lea rax, [rip + sa_heap]";
    e "    add rax, rcx";
    e "    mov [rax], r8";
    e "    mov [rax+8], r8";
    e "    mov [rax+16], r8";
    e "    mov rcx, r8";
    e "    mov rsi, r10";
    e "    lea rdi, [rax+24]";
    e "    cld";
    e "    rep movsb";
    e "    lea rax, [rax+8]";
    e "    ret";
    e ".Lsa_fmt_fail:";
    e "    xor eax, eax";
    e "    ret";
    e ".Lsa_fmt_core:";
    e "    push r12";
    e "    mov r12, r10";
    e "    mov rcx, rsi";
    e "    test rcx, rcx";
    e "    jnz .Lfmt_core_base_ok";
    e "    mov ecx, 10";
    e ".Lfmt_core_base_ok:";
    e "    test r8, r8";
    e "    jnz .Lfmt_core_loop";
    e "    dec r10";
    e "    mov byte ptr [r10], 48";
    e "    jmp .Lfmt_core_sign";
    e ".Lfmt_core_loop:";
    e "    mov rax, r8";
    e "    xor edx, edx";
    e "    div rcx";
    e "    mov r8, rax";
    e "    cmp dl, 10";
    e "    jb .Lfmt_core_dig";
    e "    add dl, 87";
    e "    jmp .Lfmt_core_store";
    e ".Lfmt_core_dig:";
    e "    add dl, 48";
    e ".Lfmt_core_store:";
    e "    dec r10";
    e "    mov [r10], dl";
    e "    test r8, r8";
    e "    jnz .Lfmt_core_loop";
    e ".Lfmt_core_sign:";
    e "    test r9d, r9d";
    e "    jz .Lfmt_core_len";
    e "    dec r10";
    e "    mov byte ptr [r10], 45";
    e ".Lfmt_core_len:";
    e "    mov r11, r12";
    e "    sub r11, r10";
    e "    pop r12";
    e "    ret";
    e "sa_fmt_true_str:";
    e "    .ascii \"true\"";
    e "sa_fmt_false_str:";
    e "    .ascii \"false\""
  end;
  if declared "sa_fmt_i64" && not (defined "sa_fmt_i64") then begin
    e "sa_fmt_i64:";
    e "    sub rsp, 64";
    e "    mov r8, rdi";
    e "    xor r9d, r9d";
    e "    test rdi, rdi";
    e "    jns .Lfmt_i64_go";
    e "    neg rdi";
    e "    mov r8, rdi";
    e "    mov r9d, 1";
    e ".Lfmt_i64_go:";
    e "    lea r10, [rsp+64]";
    e "    call .Lsa_fmt_core";
    e "    call .Lsa_fmt_finish";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_u64" && not (defined "sa_fmt_u64") then begin
    e "sa_fmt_u64:";
    e "    sub rsp, 64";
    e "    mov r8, rdi";
    e "    xor r9d, r9d";
    e "    lea r10, [rsp+64]";
    e "    call .Lsa_fmt_core";
    e "    call .Lsa_fmt_finish";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_bool" && not (defined "sa_fmt_bool") then begin
    e "sa_fmt_bool:";
    e "    test rdi, rdi";
    e "    jnz .Lfmt_bool_true";
    e "    lea r10, [rip + sa_fmt_false_str]";
    e "    mov r11d, 5";
    e "    jmp .Lsa_fmt_finish";
    e ".Lfmt_bool_true:";
    e "    lea r10, [rip + sa_fmt_true_str]";
    e "    mov r11d, 4";
    e "    jmp .Lsa_fmt_finish"
  end;
  if declared "sa_fmt_bytes" && not (defined "sa_fmt_bytes") then begin
    e "sa_fmt_bytes:";
    e "    mov r10, rdi";
    e "    mov r11, rsi";
    e "    jmp .Lsa_fmt_finish"
  end;
  (* _into variants: (value, base, out, out_cap, &out_len) -> i32 status *)
  if declared "sa_fmt_u64_into" && not (defined "sa_fmt_u64_into") then begin
    e "sa_fmt_u64_into:";
    e "    sub rsp, 64";
    e "    push r8";
    e "    push rdx";
    e "    push rcx";
    e "    mov r8, rdi";
    e "    xor r9d, r9d";
    e "    lea r10, [rsp+64]";
    e "    call .Lsa_fmt_core";
    e "    pop rcx";
    e "    pop rdx";
    e "    pop r8";
    e "    mov [r8], r11";
    e "    cmp rcx, r11";
    e "    cmovae rcx, r11";
    e "    mov rsi, r10";
    e "    mov rdi, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_i64_into" && not (defined "sa_fmt_i64_into") then begin
    e "sa_fmt_i64_into:";
    e "    sub rsp, 64";
    e "    push r8";
    e "    push rdx";
    e "    push rcx";
    e "    mov r8, rdi";
    e "    xor r9d, r9d";
    e "    test rdi, rdi";
    e "    jns .Lfmt_i64_into_go";
    e "    neg rdi";
    e "    mov r8, rdi";
    e "    mov r9d, 1";
    e ".Lfmt_i64_into_go:";
    e "    lea r10, [rsp+64]";
    e "    call .Lsa_fmt_core";
    e "    pop rcx";
    e "    pop rdx";
    e "    pop r8";
    e "    mov [r8], r11";
    e "    cmp rcx, r11";
    e "    cmovae rcx, r11";
    e "    mov rsi, r10";
    e "    mov rdi, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_bool_into" && not (defined "sa_fmt_bool_into") then begin
    e "sa_fmt_bool_into:";
    e "    test rdi, rdi";
    e "    jnz .Lfmt_bool_into_true";
    e "    lea r10, [rip + sa_fmt_false_str]";
    e "    mov r11d, 5";
    e "    jmp .Lfmt_into_copy";
    e ".Lfmt_bool_into_true:";
    e "    lea r10, [rip + sa_fmt_true_str]";
    e "    mov r11d, 4";
    e ".Lfmt_into_copy:";
    e "    mov [r8], r11";
    e "    cmp rcx, r11";
    e "    cmovae rcx, r11";
    e "    mov rsi, r10";
    e "    mov rdi, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_fmt_bytes_into" && not (defined "sa_fmt_bytes_into") then begin
    e "sa_fmt_bytes_into:";
    e "    mov r10, rdi";
    e "    mov r11, rsi";
    e "    mov [r8], r11";
    e "    cmp rcx, r11";
    e "    cmovae rcx, r11";
    e "    mov rsi, r10";
    e "    mov rdi, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    ret"
  end;
  (* ---- canned compat externs (mirroring sci runtime values) ---- *)
  if declared "fd_open" && not (defined "fd_open") then begin e "fd_open:"; e "    mov eax, 3"; e "    ret" end;
  if declared "fd_read" && not (defined "fd_read") then begin e "fd_read:"; e "    mov eax, 3"; e "    ret" end;
  if declared "fd_close" && not (defined "fd_close") then begin e "fd_close:"; e "    xor eax, eax"; e "    ret" end;
  if declared "signal" && not (defined "signal") then begin e "signal:"; e "    mov rax, rdi"; e "    ret" end;
  if declared "sqlite3_prepare" && not (defined "sqlite3_prepare") then begin e "sqlite3_prepare:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sqlite3_step" && not (defined "sqlite3_step") then begin e "sqlite3_step:"; e "    mov eax, 1"; e "    ret" end;
  if declared "sqlite3_finalize" && not (defined "sqlite3_finalize") then begin e "sqlite3_finalize:"; e "    xor eax, eax"; e "    ret" end;
  if declared "dlopen" && not (defined "dlopen") then begin e "dlopen:"; e "    lea rax, [rip + sa_dlopen_cookie]"; e "    ret" end;
  if declared "dlsym" && not (defined "dlsym") then begin e "dlsym:"; e "    lea rax, [rip + sa_dlsym_cookie]"; e "    ret" end;
  if declared "dlclose" && not (defined "dlclose") then begin e "dlclose:"; e "    xor eax, eax"; e "    ret" end;
  if declared "npm_totalmem" && not (defined "npm_totalmem") then begin
    e "npm_totalmem:";
    e "    sub rsp, 136";
    e "    mov rdi, rsp";
    e "    mov eax, 99";
    e "    syscall";
    e "    mov rax, [rsp+32]";
    e "    add rsp, 136";
    e "    ret"
  end;
  if declared "npm_parallelism" && not (defined "npm_parallelism") then begin
    e "npm_parallelism:";
    e "    sub rsp, 136";
    e "    xor edi, edi";
    e "    mov esi, 128";
    e "    mov rdx, rsp";
    e "    mov eax, 204";
    e "    syscall";
    e "    xor ecx, ecx";
    e "    xor r8d, r8d";
    e ".Lnpm_par_top:";
    e "    cmp rcx, 128";
    e "    jae .Lnpm_par_done";
    e "    movzx eax, byte ptr [rsp+rcx]";
    e "    popcnt r9, rax";
    e "    add r8, r9";
    e "    inc rcx";
    e "    jmp .Lnpm_par_top";
    e ".Lnpm_par_done:";
    e "    mov rax, r8";
    e "    add rsp, 136";
    e "    ret"
  end;
  List.iter
    (fun nm ->
       if declared nm && not (defined nm) then begin
         e (nm ^ ":");
         e "    test rsi, rsi";
         e ("    jz .L" ^ nm ^ "_no");
         e "    cmp byte ptr [rdi], 47";
         e ("    jne .L" ^ nm ^ "_no");
         e "    mov eax, 1";
         e "    ret";
         e ("." ^ "L" ^ nm ^ "_no:");
         e "    xor eax, eax";
         e "    ret"
       end)
    [ "npm_isabs"; "npm_ns_isabs" ];
  List.iter
    (fun nm ->
       if declared nm && not (defined nm) then begin
         e (nm ^ ":");
         e "    cmp rsi, rcx";
         e ("    jne .L" ^ nm ^ "_no");
         e "    xor ecx, ecx";
         e ("." ^ "L" ^ nm ^ "_top:");
         e "    cmp rcx, rsi";
         e ("    jae .L" ^ nm ^ "_yes");
         e "    movzx eax, byte ptr [rdi+rcx]";
         e "    movzx r8d, byte ptr [rdx+rcx]";
         e "    cmp rax, r8";
         e ("    jne .L" ^ nm ^ "_no");
         e "    inc rcx";
         e ("    jmp .L" ^ nm ^ "_top");
         e ("." ^ "L" ^ nm ^ "_yes:");
         e "    mov eax, 1";
         e "    ret";
         e ("." ^ "L" ^ nm ^ "_no:");
         e "    xor eax, eax";
         e "    ret"
       end)
    [ "npm_iseq"; "npm_ns_iseq" ];
  (* shared bump allocator for handle fakes *)
  if List.exists (fun n -> declared n && not (defined n))
       [ "ee_new"; "os_user_info"; "hash_new"; "hash_digest" ]
  then begin
    e ".Lsa_bump_alloc:";
    e "    mov r8, rsi";
    e "    mov rcx, [rip + sa_heap_cursor]";
    e "    mov rdx, rcx";
    e "    add rdx, r8";
    e "    add rdx, 23";
    e "    and rdx, -16";
    e "    cmp rdx, 16777216";
    e "    ja .Lsa_bump_fail";
    e "    mov [rip + sa_heap_cursor], rdx";
    e "    lea rax, [rip + sa_heap]";
    e "    add rax, rcx";
    e "    mov [rax], r8";
    e "    add rax, 8";
    e "    ret";
    e ".Lsa_bump_fail:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "ee_new" && not (defined "ee_new") then begin
    e "ee_new:";
    e "    mov esi, 16";
    e "    call .Lsa_bump_alloc";
    e "    mov qword ptr [rax+8], 0";
    e "    ret"
  end;
  if declared "ee_max_listeners" && not (defined "ee_max_listeners") then begin e "ee_max_listeners:"; e "    mov eax, 10"; e "    ret" end;
  if declared "ee_on" && not (defined "ee_on") then begin
    e "ee_on:";
    e "    mov [rdi+8], rcx";
    e "    mov rax, rdi";
    e "    ret"
  end;
  if declared "ee_emit" && not (defined "ee_emit") then begin
    e "ee_emit:";
    e "    mov rax, [rdi+8]";
    e "    test rax, rax";
    e "    jz .Lee_emit_none";
    e "    mov r8, [rip + sa_cb_tail]";
    e "    mov r9, r8";
    e "    and r9, 15";
    e "    lea r10, [rip + sa_cb_fn]";
    e "    mov [r10+r9*8], rax";
    e "    lea r10, [rip + sa_cb_arg]";
    e "    mov [r10+r9*8], rcx";
    e "    inc r8";
    e "    mov [rip + sa_cb_tail], r8";
    e "    mov eax, 1";
    e "    ret";
    e ".Lee_emit_none:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_js_make_callback" && not (defined "sa_js_make_callback") then begin
    e "sa_js_make_callback:";
    e "    mov rax, rdi";
    e "    ret"
  end;
  if declared "sa_js_callback_poll" && not (defined "sa_js_callback_poll") then begin
    e "sa_js_callback_poll:";
    e "    mov rcx, [rip + sa_cb_head]";
    e "    cmp rcx, [rip + sa_cb_tail]";
    e "    jae .Lpoll_empty";
    e "    mov r8, rcx";
    e "    and r8, 15";
    e "    lea r9, [rip + sa_cb_fn]";
    e "    mov rax, [r9+r8*8]";
    e "    mov [rdi], rax";
    e "    mov qword ptr [rsi], 1";
    e "    lea r9, [rip + sa_cb_arg]";
    e "    mov rax, [r9+r8*8]";
    e "    mov [rdx], rax";
    e "    inc rcx";
    e "    mov [rip + sa_cb_head], rcx";
    e "    mov eax, 1";
    e "    ret";
    e ".Lpoll_empty:";
    e "    mov qword ptr [rsi], 0";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_js_value_release" && not (defined "sa_js_value_release") then begin e "sa_js_value_release:"; e "    xor eax, eax"; e "    ret" end;
  if declared "os_user_info" && not (defined "os_user_info") then begin
    e "os_user_info:";
    e "    mov esi, 72";
    e "    call .Lsa_bump_alloc";
    e "    mov qword ptr [rax], 4";
    e "    lea r10, [rip + sa_username_str]";
    e "    mov ecx, [r10]";
    e "    mov [rax+16], ecx";
    e "    ret";
    e "sa_username_str:";
    e "    .ascii \"user\""
  end;
  if declared "ui_username" && not (defined "ui_username") then begin
    e "ui_username:";
    e "    mov rax, [rdi]";
    e "    mov [rcx], rax";
    e "    cmp rdx, rax";
    e "    jb .Lui_too_long";
    e "    lea r9, [rdi+16]";
    e "    mov r10, rsi";
    e "    mov rsi, r9";
    e "    mov rdi, r10";
    e "    mov rcx, rax";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    ret";
    e ".Lui_too_long:";
    e "    mov eax, 1";
    e "    ret"
  end;
  if declared "hash_new" && not (defined "hash_new") then begin
    e "hash_new:";
    e "    mov esi, 1024";
    e "    jmp .Lsa_bump_alloc"
  end;
  if declared "hash_update" && not (defined "hash_update") then begin
    e "hash_update:";
    e "    mov rax, rdi";
    e "    ret"
  end;
  if declared "hash_digest" && not (defined "hash_digest") then begin
    e "hash_digest:";
    e "    mov esi, 40";
    e "    call .Lsa_bump_alloc";
    e "    mov qword ptr [rax], 32";
    e "    ret"
  end;
  if declared "buf_length" && not (defined "buf_length") then begin
    e "buf_length:";
    e "    mov rax, [rdi]";
    e "    ret"
  end;
  if declared "pthread_spawn" && not (defined "pthread_spawn") then begin
    e "pthread_spawn:";
    e "    mov [rip + sa_thread_entry], rdi";
    e "    mov [rip + sa_thread_arg], rsi";
    e "    xor edi, edi";
    e "    mov esi, 1048576";
    e "    mov edx, 3";
    e "    mov r10d, 34";
    e "    mov r8, -1";
    e "    xor r9d, r9d";
    e "    mov eax, 9";
    e "    syscall";
    e "    test rax, rax";
    e "    js .Lpthread_spawn_fail";
    e "    lea rsi, [rax+1048576]";
    e "    and rsi, -16";
    e "    mov edi, 0x350F00";
    e "    lea rdx, [rip + sa_thread_tid]";
    e "    mov r10, rdx";
    e "    xor r8d, r8d";
    e "    mov eax, 56";
    e "    syscall";
    e "    test rax, rax";
    e "    jnz .Lpthread_spawn_parent";
    e "    mov rdi, [rip + sa_thread_arg]";
    e "    call qword ptr [rip + sa_thread_entry]";
    e "    mov eax, 60";
    e "    syscall";
    e "    ud2";
    e ".Lpthread_spawn_parent:";
    e "    ret";
    e ".Lpthread_spawn_fail:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_pthread_join" && not (defined "sa_pthread_join") then begin
    e "sa_pthread_join:";
    e ".Lpthread_join_wait:";
    e "    mov rax, [rip + sa_thread_tid]";
    e "    test rax, rax";
    e "    jz .Lpthread_join_done";
    e "    lea rdi, [rip + sa_thread_tid]";
    e "    xor esi, esi";
    e "    mov rdx, rax";
    e "    xor r10d, r10d";
    e "    mov eax, 202";
    e "    syscall";
    e "    jmp .Lpthread_join_wait";
    e ".Lpthread_join_done:";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "pthread_drop" && not (defined "pthread_drop") then begin
    e "pthread_drop:";
    e "    ret"
  end;
  (* ---- task / chan / sync / coop / global externs ----
     Synchronous model mirroring the interpreter: sa_task_spawn runs
     the entry to completion inline (its writes through the shared
     arg block are visible at join); channels are bounded ring
     buffers whose send never blocks in this model, which preserves
     the observable output of the blocking demos. *)
  if declared "sa_task_spawn" && not (defined "sa_task_spawn") then begin
    e "sa_task_spawn:";
    e "    push rbx";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    mov rbx, rdx";
    e "    mov r12, rdi";
    e "    mov r13, rsi";
    e "    mov rax, [rip + sa_task_next]";
    e "    inc rax";
    e "    mov [rip + sa_task_next], rax";
    e "    mov r14, rax";
    e "    mov [rbx], rax";
    e "    mov rdi, r13";
    e "    call r12";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    pop rbx";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_task_join" && not (defined "sa_task_join") then begin e "sa_task_join:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_task_yield" && not (defined "sa_task_yield") then begin e "sa_task_yield:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_task_sleep_ms" && not (defined "sa_task_sleep_ms") then begin
    e "sa_task_sleep_ms:";
    e "    sub rsp, 16";
    e "    mov rax, rdi";
    e "    xor edx, edx";
    e "    mov ecx, 1000";
    e "    div rcx";
    e "    mov [rsp], rax";
    e "    imul rdx, rdx, 1000000";
    e "    mov [rsp+8], rdx";
    e "    lea rdi, [rsp]";
    e "    xor esi, esi";
    e "    mov eax, 35";
    e "    syscall";
    e "    add rsp, 16";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_chan_make" && not (defined "sa_chan_make") then begin
    e "sa_chan_make:";
    e "    mov rax, [rip + sa_chan_next]";
    e "    inc rax";
    e "    mov [rip + sa_chan_next], rax";
    e "    mov rcx, rax";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    lea rdx, [rip + sa_chan_head]";
    e "    mov qword ptr [rdx+rcx*8], 0";
    e "    lea rdx, [rip + sa_chan_tail]";
    e "    mov qword ptr [rdx+rcx*8], 0";
    e "    mov [rsi], rax";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_chan_send" && not (defined "sa_chan_send") then begin
    e "sa_chan_send:";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    push rcx";
    e "    lea rdx, [rip + sa_chan_tail]";
    e "    mov rax, [rdx+rcx*8]";
    e "    mov r8, rax";
    e "    and r8, 63";
    e "    shl rcx, 10";
    e "    shl r8, 4";
    e "    add rcx, r8";
    e "    lea rdx, [rip + sa_chan_buf]";
    e "    add rdx, rcx";
    e "    mov rcx, [rsi]";
    e "    mov [rdx], rcx";
    e "    mov rcx, [rsi+8]";
    e "    mov [rdx+8], rcx";
    e "    pop rcx";
    e "    lea rdx, [rip + sa_chan_tail]";
    e "    inc qword ptr [rdx+rcx*8]";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_chan_recv" && not (defined "sa_chan_recv") then begin
    e "sa_chan_recv:";
    e "    push rbx";
    e "    push r12";
    e "    mov rbx, rdx";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    mov r12, rcx";
    e "    lea rdx, [rip + sa_chan_head]";
    e "    mov rax, [rdx+r12*8]";
    e "    lea rdx, [rip + sa_chan_tail]";
    e "    cmp rax, [rdx+r12*8]";
    e "    jae .Lsa_chan_recv_empty";
    e "    mov r8, rax";
    e "    and r8, 63";
    e "    mov rcx, r12";
    e "    shl rcx, 10";
    e "    shl r8, 4";
    e "    add rcx, r8";
    e "    lea rdx, [rip + sa_chan_buf]";
    e "    add rdx, rcx";
    e "    mov rcx, [rdx]";
    e "    mov [rsi], rcx";
    e "    mov rcx, [rdx+8]";
    e "    mov [rsi+8], rcx";
    e "    lea rdx, [rip + sa_chan_head]";
    e "    inc qword ptr [rdx+r12*8]";
    e "    mov qword ptr [rbx], 0";
    e "    pop r12";
    e "    pop rbx";
    e "    xor eax, eax";
    e "    ret";
    e ".Lsa_chan_recv_empty:";
    e "    mov qword ptr [rsi], 0";
    e "    mov qword ptr [rsi+8], 0";
    e "    mov qword ptr [rbx], 1";
    e "    pop r12";
    e "    pop rbx";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_chan_close" && not (defined "sa_chan_close") then begin e "sa_chan_close:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_chan_select" && not (defined "sa_chan_select") then begin
    e "sa_chan_select:";
    e "    push rbx";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    push r15";
    e "    sub rsp, 32";
    e "    mov rax, [rsp+80]";
    e "    mov [rsp], rax";
    e "    mov rax, [rsp+88]";
    e "    mov [rsp+8], rax";
    e "    mov [rsp+24], r8";
    e "    mov rbx, rdi";
    e "    mov r12, rsi";
    e "    mov r13, rdx";
    e "    mov r14, rcx";
    e "    xor r15, r15";
    e ".Lsa_select_loop:";
    e "    cmp r15, r14";
    e "    jae .Lsa_select_none";
    e "    mov rax, [rbx+r15*8]";
    e "    dec rax";
    e "    and eax, 63";
    e "    mov r9d, [r12+r15*4]";
    e "    test r9d, r9d";
    e "    jnz .Lsa_select_send";
    e "    lea r10, [rip + sa_chan_head]";
    e "    mov r11, [r10+rax*8]";
    e "    lea r10, [rip + sa_chan_tail]";
    e "    cmp r11, [r10+rax*8]";
    e "    jae .Lsa_select_next";
    e "    mov [rsp+16], rax";
    e "    mov r10, rax";
    e "    shl r10, 10";
    e "    mov rax, r11";
    e "    and rax, 63";
    e "    shl rax, 4";
    e "    add r10, rax";
    e "    lea rax, [rip + sa_chan_buf]";
    e "    add rax, r10";
    e "    mov rcx, r15";
    e "    shl rcx, 4";
    e "    add rcx, r13";
    e "    mov r10, [rax]";
    e "    mov [rcx], r10";
    e "    mov r10, [rax+8]";
    e "    mov [rcx+8], r10";
    e "    mov rax, [rsp+16]";
    e "    lea r10, [rip + sa_chan_head]";
    e "    inc qword ptr [r10+rax*8]";
    e "    jmp .Lsa_select_chosen";
    e ".Lsa_select_send:";
    e "    mov [rsp+16], rax";
    e "    lea r10, [rip + sa_chan_tail]";
    e "    mov r11, [r10+rax*8]";
    e "    mov r10, rax";
    e "    shl r10, 10";
    e "    mov rax, r11";
    e "    and rax, 63";
    e "    shl rax, 4";
    e "    add r10, rax";
    e "    lea rax, [rip + sa_chan_buf]";
    e "    add rax, r10";
    e "    mov rcx, r15";
    e "    shl rcx, 4";
    e "    add rcx, r13";
    e "    mov r10, [rcx]";
    e "    mov [rax], r10";
    e "    mov r10, [rcx+8]";
    e "    mov [rax+8], r10";
    e "    mov rax, [rsp+16]";
    e "    lea r10, [rip + sa_chan_tail]";
    e "    inc qword ptr [r10+rax*8]";
    e "    jmp .Lsa_select_chosen";
    e ".Lsa_select_next:";
    e "    inc r15";
    e "    jmp .Lsa_select_loop";
    e ".Lsa_select_none:";
    e "    cmp qword ptr [rsp+24], 0";
    e "    je .Lsa_select_blocked";
    e "    mov rax, [rsp]";
    e "    mov qword ptr [rax], -1";
    e "    xor eax, eax";
    e "    jmp .Lsa_select_ret";
    e ".Lsa_select_blocked:";
    e "    mov eax, 1073741824";
    e "    jmp .Lsa_select_ret";
    e ".Lsa_select_chosen:";
    e "    mov rax, [rsp]";
    e "    mov [rax], r15";
    e "    mov rax, [rsp+8]";
    e "    mov qword ptr [rax], 0";
    e "    xor eax, eax";
    e ".Lsa_select_ret:";
    e "    add rsp, 32";
    e "    pop r15";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    pop rbx";
    e "    ret"
  end;
  if declared "sa_sync_mutex_new" && not (defined "sa_sync_mutex_new") then begin
    e "sa_sync_mutex_new:";
    e "    mov rax, [rip + sa_sync_next]";
    e "    inc rax";
    e "    mov [rip + sa_sync_next], rax";
    e "    mov [rdi], rax";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_mutex_lock" && not (defined "sa_sync_mutex_lock") then begin
    e "sa_sync_mutex_lock:";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    lea rdx, [rip + sa_mutex_state]";
    e "    mov qword ptr [rdx+rcx*8], 1";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_mutex_unlock" && not (defined "sa_sync_mutex_unlock") then begin
    e "sa_sync_mutex_unlock:";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    lea rdx, [rip + sa_mutex_state]";
    e "    mov qword ptr [rdx+rcx*8], 0";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_waitgroup_new" && not (defined "sa_sync_waitgroup_new") then begin
    e "sa_sync_waitgroup_new:";
    e "    mov rax, [rip + sa_sync_next]";
    e "    inc rax";
    e "    mov [rip + sa_sync_next], rax";
    e "    mov [rdi], rax";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_waitgroup_add" && not (defined "sa_sync_waitgroup_add") then begin
    e "sa_sync_waitgroup_add:";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    lea rdx, [rip + sa_wg_count]";
    e "    add [rdx+rcx*8], rsi";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_waitgroup_done" && not (defined "sa_sync_waitgroup_done") then begin
    e "sa_sync_waitgroup_done:";
    e "    mov rcx, rdi";
    e "    dec rcx";
    e "    and ecx, 63";
    e "    lea rdx, [rip + sa_wg_count]";
    e "    dec qword ptr [rdx+rcx*8]";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_sync_waitgroup_wait" && not (defined "sa_sync_waitgroup_wait") then begin e "sa_sync_waitgroup_wait:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_coop_take_result" && not (defined "sa_coop_take_result") then begin
    e "sa_coop_take_result:";
    e "    mov qword ptr [rdi], 0";
    e "    mov eax, 1";
    e "    ret"
  end;
  if declared "sa_coop_finish" && not (defined "sa_coop_finish") then begin e "sa_coop_finish:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_coop_run_main" && not (defined "sa_coop_run_main") then begin
    e "sa_coop_run_main:";
    e "    push r12";
    e "    push r13";
    e "    sub rsp, 8";
    e "    mov r12, rdi";
    e "    mov r13, rsi";
    e "    mov rdi, r13";
    e "    call r12";
    e "    add rsp, 8";
    e "    pop r13";
    e "    pop r12";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_global_u64_add" && not (defined "sa_global_u64_add") then begin
    e "sa_global_u64_add:";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    push r15";
    e "    mov r12, rdi";
    e "    mov r13, rsi";
    e "    mov r14, rdx";
    e "    mov r15, rcx";
    e "    xor r8d, r8d";
    e ".Lsa_glob_loop:";
    e "    cmp r8, 64";
    e "    jae .Lsa_glob_full";
    e "    mov rax, r8";
    e "    shl rax, 5";
    e "    lea r9, [rip + sa_glob_tab]";
    e "    add r9, rax";
    e "    cmp qword ptr [r9], 0";
    e "    je .Lsa_glob_new";
    e "    cmp [r9+16], r13";
    e "    jne .Lsa_glob_next";
    e "    mov r10, [r9+8]";
    e "    xor ecx, ecx";
    e ".Lsa_glob_cmp:";
    e "    cmp rcx, r13";
    e "    jae .Lsa_glob_found";
    e "    movzx eax, byte ptr [r12+rcx]";
    e "    movzx edx, byte ptr [r10+rcx]";
    e "    cmp rax, rdx";
    e "    jne .Lsa_glob_next";
    e "    inc rcx";
    e "    jmp .Lsa_glob_cmp";
    e ".Lsa_glob_next:";
    e "    inc r8";
    e "    jmp .Lsa_glob_loop";
    e ".Lsa_glob_found:";
    e "    add [r9+24], r14";
    e "    mov rax, [r9+24]";
    e "    mov [r15], rax";
    e "    jmp .Lsa_glob_done";
    e ".Lsa_glob_new:";
    e "    mov rax, r13";
    e "    inc rax";
    e "    mov [r9], rax";
    e "    mov [r9+8], r12";
    e "    mov [r9+16], r13";
    e "    mov [r9+24], r14";
    e "    mov [r15], r14";
    e "    jmp .Lsa_glob_done";
    e ".Lsa_glob_full:";
    e "    mov [r15], r14";
    e ".Lsa_glob_done:";
    e "    pop r15";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    xor eax, eax";
    e "    ret"
  end;
  if declared "sa_global_u64_get" && not (defined "sa_global_u64_get") then begin
    e "sa_global_u64_get:";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    mov r12, rdi";
    e "    mov r13, rsi";
    e "    mov r14, rdx";
    e "    xor r8d, r8d";
    e ".Lsa_glob_get_loop:";
    e "    cmp r8, 64";
    e "    jae .Lsa_glob_get_none";
    e "    mov rax, r8";
    e "    shl rax, 5";
    e "    lea r9, [rip + sa_glob_tab]";
    e "    add r9, rax";
    e "    cmp qword ptr [r9], 0";
    e "    je .Lsa_glob_get_next";
    e "    cmp [r9+16], r13";
    e "    jne .Lsa_glob_get_next";
    e "    mov r10, [r9+8]";
    e "    xor ecx, ecx";
    e ".Lsa_glob_get_cmp:";
    e "    cmp rcx, r13";
    e "    jae .Lsa_glob_get_found";
    e "    movzx eax, byte ptr [r12+rcx]";
    e "    movzx edx, byte ptr [r10+rcx]";
    e "    cmp rax, rdx";
    e "    jne .Lsa_glob_get_next";
    e "    inc rcx";
    e "    jmp .Lsa_glob_get_cmp";
    e ".Lsa_glob_get_next:";
    e "    inc r8";
    e "    jmp .Lsa_glob_get_loop";
    e ".Lsa_glob_get_found:";
    e "    mov rax, [r9+24]";
    e "    mov [r14], rax";
    e "    jmp .Lsa_glob_get_done";
    e ".Lsa_glob_get_none:";
    e "    mov qword ptr [r14], 0";
    e ".Lsa_glob_get_done:";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    xor eax, eax";
    e "    ret"
  end;
  (* ---- sa_io_* (ASM) ---- *)
  if List.exists (fun fs -> Util.starts_with fs.fname "sa_io_") m.sigs then begin
      e ".Lio_alloc_raw:";
      e "    mov rcx, [rip + sa_heap_cursor]";
      e "    mov rdx, rcx";
      e "    add rdx, r8";
      e "    add rdx, 8";
      e "    and rdx, -16";
      e "    cmp rdx, 16777216";
      e "    ja .Lio_alloc_raw_fail";
      e "    mov [rip + sa_heap_cursor], rdx";
      e "    lea rax, [rip + sa_heap]";
      e "    add rax, rcx";
      e "    ret";
      e ".Lio_alloc_raw_fail:";
      e "    xor eax, eax";
      e "    ret";
      e ".Lio_write_loop:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    xor r14, r14";
      e ".Lio_wl_loop:";
      e "    cmp r14, r13";
      e "    jae .Lio_wl_ok";
      e "    mov rdi, rbx";
      e "    lea rsi, [r12+r14]";
      e "    mov rdx, r13";
      e "    sub rdx, r14";
      e "    mov eax, 1";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lio_wl_fail";
      e "    add r14, rax";
      e "    jmp .Lio_wl_loop";
      e ".Lio_wl_ok:";
      e "    xor eax, eax";
      e "    jmp .Lio_wl_out";
      e ".Lio_wl_fail:";
      e "    mov rax, -1";
      e ".Lio_wl_out:";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_read_loop:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    xor r14, r14";
      e ".Lio_rl_loop:";
      e "    cmp r14, r13";
      e "    jae .Lio_rl_ok";
      e "    mov rdi, rbx";
      e "    lea rsi, [r12+r14]";
      e "    mov rdx, r13";
      e "    sub rdx, r14";
      e "    xor r10d, r10d";
      e "    xor r8d, r8d";
      e "    xor r9d, r9d";
      e "    mov eax, 45";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lio_rl_done";
      e "    add r14, rax";
      e "    jmp .Lio_rl_loop";
      e ".Lio_rl_done:";
      e "    test r14, r14";
      e "    jnz .Lio_rl_ok";
      e "    mov rax, -1";
      e "    jmp .Lio_rl_out";
      e ".Lio_rl_ok:";
      e "    mov rax, r14";
      e ".Lio_rl_out:";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_io_stdin" || declared "sa_io_stdout" || declared "sa_io_stderr" || declared "sa_io_flush" || declared "sa_io_close" || declared "sa_io_buffer_data" || declared "sa_io_buffer_len" || declared "sa_io_buffer_free") && not (defined "sa_io_stdin") && not (defined "sa_io_stdout") && not (defined "sa_io_stderr") && not (defined "sa_io_flush") && not (defined "sa_io_close") && not (defined "sa_io_buffer_data") && not (defined "sa_io_buffer_len") && not (defined "sa_io_buffer_free") then begin
      e "sa_io_stdin:";
      e "    mov eax, 1";
      e "    ret";
      e "sa_io_stdout:";
      e "    mov eax, 2";
      e "    ret";
      e "sa_io_stderr:";
      e "    mov eax, 3";
      e "    ret";
      e "sa_io_flush:";
      e "    xor eax, eax";
      e "    ret";
      e "sa_io_close:";
      e "    cmp rdi, 1";
      e "    jb .Lio_close_bad";
      e "    cmp rdi, 3";
      e "    ja .Lio_close_bad";
      e "    xor eax, eax";
      e "    ret";
      e ".Lio_close_bad:";
      e "    mov eax, 2";
      e "    ret";
      e "sa_io_buffer_data:";
      e "    lea rax, [rdi+16]";
      e "    ret";
      e "sa_io_buffer_len:";
      e "    mov rax, [rdi]";
      e "    ret";
      e "sa_io_buffer_free:";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_io_write" && not (defined "sa_io_write") then begin
      e "sa_io_write:";
      e "    cmp rdi, 1";
      e "    jb .Lio_write_bad";
      e "    cmp rdi, 3";
      e "    ja .Lio_write_bad";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    dec rdi";
      e "    call .Lio_write_loop";
      e "    test rax, rax";
      e "    jnz .Lio_write_fail";
      e "    mov [r14], r13";
      e "    xor eax, eax";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_write_fail:";
      e "    mov eax, 6";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_write_bad:";
      e "    mov eax, 2";
      e "    ret";
  end;
  if declared "sa_io_write_all" && not (defined "sa_io_write_all") then begin
      e "sa_io_write_all:";
      e "    cmp rdi, 1";
      e "    jb .Lio_wall_bad";
      e "    cmp rdi, 3";
      e "    ja .Lio_wall_bad";
      e "    dec rdi";
      e "    call .Lio_write_loop";
      e "    test rax, rax";
      e "    jnz .Lio_wall_bad";
      e "    xor eax, eax";
      e "    ret";
      e ".Lio_wall_bad:";
      e "    mov eax, 6";
      e "    ret";
  end;
  if (declared "sa_io_read" || declared "sa_io_read_exact") && not (defined "sa_io_read") && not (defined "sa_io_read_exact") then begin
      e "sa_io_read:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    cmp rbx, 1";
      e "    jne .Lio_read_bad";
      e "    dec rbx";
      e "    mov rdi, rbx";
      e "    mov rsi, r12";
      e "    mov rdx, r13";
      e "    xor r10d, r10d";
      e "    xor r8d, r8d";
      e "    xor r9d, r9d";
      e "    mov eax, 45";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lio_read_bad";
      e "    mov [r14], rax";
      e "    xor eax, eax";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_read_bad:";
      e "    mov eax, 2";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_io_read_exact:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    cmp rbx, 1";
      e "    jne .Lio_readx_bad";
      e "    mov rdi, rbx";
      e "    dec rdi";
      e "    mov rsi, r12";
      e "    mov rdx, r13";
      e "    call .Lio_read_loop";
      e "    cmp rax, r13";
      e "    jne .Lio_readx_bad";
      e "    xor eax, eax";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_readx_bad:";
      e "    mov eax, 6";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_io_read_line" && not (defined "sa_io_read_line") then begin
      e "sa_io_read_line:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    cmp r12, 1";
      e "    jne .Lio_line_bad";
      e "    mov r8, r13";
      e "    add r8, 24";
      e "    call .Lio_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lio_line_bad";
      e "    mov rbx, rax";
      e "    lea r15, [rax+24]";
      e "    xor r13, r13";
      e ".Lio_line_loop:";
      e "    cmp r13, [rsp+40]";
      e "    jae .Lio_line_done";
      e "    mov rdi, r12";
      e "    dec rdi";
      e "    lea rsi, [rsp]";
      e "    mov edx, 1";
      e "    xor r10d, r10d";
      e "    xor r8d, r8d";
      e "    xor r9d, r9d";
      e "    mov eax, 45";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lio_line_done";
      e "    movzx eax, byte ptr [rsp]";
      e "    mov [r15], al";
      e "    inc r15";
      e "    inc r13";
      e "    cmp al, 10";
      e "    jne .Lio_line_loop";
      e ".Lio_line_done:";
      e "    lea rax, [rbx+8]";
      e "    mov [rax], r13";
      e "    mov [r14], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_line_bad:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_io_writev_all" || declared "sa_io_writev_pairs") && not (defined "sa_io_writev_all") && not (defined "sa_io_writev_pairs") then begin
      e "sa_io_writev_all:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    cmp rbx, 1";
      e "    jb .Lio_wv_bad";
      e "    cmp rbx, 3";
      e "    ja .Lio_wv_bad";
      e "    cmp r14, 16";
      e "    jb .Lio_wv_inv";
      e "    xor r15, r15";
      e ".Lio_wv_loop:";
      e "    cmp r15, r13";
      e "    jae .Lio_wv_ok";
      e "    mov rax, r15";
      e "    imul rax, r14";
      e "    add rax, r12";
      e "    mov rsi, [rax]";
      e "    mov rdx, [rax+8]";
      e "    mov rdi, rbx";
      e "    dec rdi";
      e "    call .Lio_write_loop";
      e "    test rax, rax";
      e "    jnz .Lio_wv_bad";
      e "    inc r15";
      e "    jmp .Lio_wv_loop";
      e ".Lio_wv_ok:";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_wv_inv:";
      e "    mov eax, 1";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_wv_bad:";
      e "    mov eax, 6";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_io_writev_pairs:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    cmp rbx, 1";
      e "    jb .Lio_wp_bad";
      e "    cmp rbx, 3";
      e "    ja .Lio_wp_bad";
      e "    xor r9, r9";
      e ".Lio_wp_loop:";
      e "    cmp r9, r15";
      e "    jae .Lio_wp_ok";
      e "    mov rax, r9";
      e "    shl rax, 4";
      e "    add rax, r14";
      e "    mov r10, [rax]";
      e "    mov r11, [rax+8]";
      e "    cmp r10, 0";
      e "    jae .Lio_wp_lo_ok";
      e "    xor r10d, r10d";
      e ".Lio_wp_lo_ok:";
      e "    cmp r11, r13";
      e "    jbe .Lio_wp_hi_ok";
      e "    mov r11, r13";
      e ".Lio_wp_hi_ok:";
      e "    cmp r10, r11";
      e "    jae .Lio_wp_next";
      e "    mov rsi, r12";
      e "    add rsi, r10";
      e "    mov rdx, r11";
      e "    sub rdx, r10";
      e "    mov rdi, rbx";
      e "    dec rdi";
      e "    call .Lio_write_loop";
      e "    test rax, rax";
      e "    jnz .Lio_wp_bad";
      e ".Lio_wp_next:";
      e "    inc r9";
      e "    jmp .Lio_wp_loop";
      e ".Lio_wp_ok:";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lio_wp_bad:";
      e "    mov eax, 6";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  (* ---- sa_http client/server (ASM, sockets) ---- *)
  if List.exists (fun fs -> Util.starts_with fs.fname "sa_http_") m.sigs then begin
      e ".Lh_find_sub:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    mov rbx, rsi";
      e "    mov r12, rcx";
      e "    mov r13, rdx";
      e "    mov r14, r8";
      e "    test r14, r14";
      e "    jz .Lh_find_empty";
      e "    xor r15, r15";
      e ".Lh_find_loop:";
      e "    mov rax, r12";
      e "    sub rax, r14";
      e "    cmp r15, rax";
      e "    ja .Lh_find_none";
      e "    lea r10, [rbx+r15]";
      e "    xor ecx, ecx";
      e ".Lh_find_cmp:";
      e "    cmp rcx, r14";
      e "    jae .Lh_find_hit";
      e "    movzx eax, byte ptr [r10+rcx]";
      e "    movzx r9d, byte ptr [r13+rcx]";
      e "    cmp rax, r9";
      e "    jne .Lh_find_next";
      e "    inc rcx";
      e "    jmp .Lh_find_cmp";
      e ".Lh_find_next:";
      e "    inc r15";
      e "    jmp .Lh_find_loop";
      e ".Lh_find_hit:";
      e "    mov rax, r15";
      e "    jmp .Lh_find_out";
      e ".Lh_find_none:";
      e "    mov rax, -1";
      e "    jmp .Lh_find_out";
      e ".Lh_find_empty:";
      e "    xor eax, eax";
      e ".Lh_find_out:";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_header_value:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rsi";
      e "    mov r12, rcx";
      e "    mov r13, rdx";
      e "    mov r14, r8";
      e "    xor r15, r15";
      e ".Lh_hv_line:";
      e "    cmp r15, r12";
      e "    jae .Lh_hv_none";
      e "    mov r8, r15";
      e ".Lh_hv_findnl:";
      e "    cmp r8, r12";
      e "    jae .Lh_hv_have_line";
      e "    cmp byte ptr [rbx+r8], 10";
      e "    je .Lh_hv_have_line";
      e "    inc r8";
      e "    jmp .Lh_hv_findnl";
      e ".Lh_hv_have_line:";
      e "    mov [rsp], r8";
      e "    mov r9, r8";
      e "    cmp r9, r15";
      e "    je .Lh_hv_nextline";
      e "    mov rax, r9";
      e "    dec rax";
      e "    cmp byte ptr [rbx+rax], 13";
      e "    jne .Lh_hv_scan_colon";
      e "    dec r9";
      e ".Lh_hv_scan_colon:";
      e "    mov [rsp+16], r9";
      e "    mov r10, r15";
      e ".Lh_hv_findcolon:";
      e "    cmp r10, r9";
      e "    jae .Lh_hv_nextline";
      e "    cmp byte ptr [rbx+r10], 58";
      e "    je .Lh_hv_colon";
      e "    inc r10";
      e "    jmp .Lh_hv_findcolon";
      e ".Lh_hv_colon:";
      e "    mov [rsp+8], r10";
      e "    mov r11, r15";
      e "    mov r8, r10";
      e ".Lh_hv_triml:";
      e "    cmp r11, r8";
      e "    jae .Lh_hv_trimr";
      e "    movzx eax, byte ptr [rbx+r11]";
      e "    cmp al, 32";
      e "    je .Lh_hv_triml_inc";
      e "    cmp al, 9";
      e "    je .Lh_hv_triml_inc";
      e "    jmp .Lh_hv_trimr";
      e ".Lh_hv_triml_inc:";
      e "    inc r11";
      e "    jmp .Lh_hv_triml";
      e ".Lh_hv_trimr:";
      e "    cmp r8, r11";
      e "    jbe .Lh_hv_cmp_len";
      e "    mov rax, r8";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lh_hv_trimr_dec";
      e "    cmp al, 9";
      e "    je .Lh_hv_trimr_dec";
      e "    jmp .Lh_hv_cmp_len";
      e ".Lh_hv_trimr_dec:";
      e "    dec r8";
      e "    jmp .Lh_hv_trimr";
      e ".Lh_hv_cmp_len:";
      e "    mov rax, r8";
      e "    sub rax, r11";
      e "    cmp rax, r14";
      e "    jne .Lh_hv_nextline";
      e "    lea r10, [rbx+r11]";
      e "    xor ecx, ecx";
      e ".Lh_hv_cmp:";
      e "    cmp rcx, r14";
      e "    jae .Lh_hv_match";
      e "    movzx eax, byte ptr [r10+rcx]";
      e "    movzx r9d, byte ptr [r13+rcx]";
      e "    cmp eax, 65";
      e "    jb .Lh_hv_lo1";
      e "    cmp eax, 90";
      e "    ja .Lh_hv_lo1";
      e "    add eax, 32";
      e ".Lh_hv_lo1:";
      e "    cmp r9d, 65";
      e "    jb .Lh_hv_lo2";
      e "    cmp r9d, 90";
      e "    ja .Lh_hv_lo2";
      e "    add r9d, 32";
      e ".Lh_hv_lo2:";
      e "    cmp rax, r9";
      e "    jne .Lh_hv_nextline";
      e "    inc rcx";
      e "    jmp .Lh_hv_cmp";
      e ".Lh_hv_match:";
      e "    mov r11, [rsp+8]";
      e "    inc r11";
      e "    mov r8, [rsp+16]";
      e ".Lh_hv_vtriml:";
      e "    cmp r11, r8";
      e "    jae .Lh_hv_vtrimr";
      e "    movzx eax, byte ptr [rbx+r11]";
      e "    cmp al, 32";
      e "    je .Lh_hv_vtriml_inc";
      e "    cmp al, 9";
      e "    je .Lh_hv_vtriml_inc";
      e "    jmp .Lh_hv_vtrimr";
      e ".Lh_hv_vtriml_inc:";
      e "    inc r11";
      e "    jmp .Lh_hv_vtriml";
      e ".Lh_hv_vtrimr:";
      e "    cmp r8, r11";
      e "    jbe .Lh_hv_ret";
      e "    mov rax, r8";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lh_hv_vtrimr_dec";
      e "    cmp al, 9";
      e "    je .Lh_hv_vtrimr_dec";
      e "    jmp .Lh_hv_ret";
      e ".Lh_hv_vtrimr_dec:";
      e "    dec r8";
      e "    jmp .Lh_hv_vtrimr";
      e ".Lh_hv_ret:";
      e "    mov rax, rbx";
      e "    add rax, r11";
      e "    mov r9, r8";
      e "    sub r9, r11";
      e "    jmp .Lh_hv_out";
      e ".Lh_hv_nextline:";
      e "    mov r15, [rsp]";
      e "    inc r15";
      e "    jmp .Lh_hv_line";
      e ".Lh_hv_none:";
      e "    mov rax, -1";
      e "    xor r9d, r9d";
      e ".Lh_hv_out:";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_itoa:";
      e "    push rbx";
      e "    push r12";
      e "    mov rbx, rdi";
      e "    sub rsp, 32";
      e "    lea r12, [rsp+32]";
      e "    test rax, rax";
      e "    jnz .Lh_itoa_loop";
      e "    mov byte ptr [rbx], 48";
      e "    mov eax, 1";
      e "    jmp .Lh_itoa_out";
      e ".Lh_itoa_loop:";
      e "    test rax, rax";
      e "    jz .Lh_itoa_copy";
      e "    xor edx, edx";
      e "    mov ecx, 10";
      e "    div rcx";
      e "    add edx, 48";
      e "    dec r12";
      e "    mov [r12], dl";
      e "    jmp .Lh_itoa_loop";
      e ".Lh_itoa_copy:";
      e "    lea r8, [rsp+32]";
      e "    mov rax, r8";
      e "    sub rax, r12";
      e "    mov rcx, rax";
      e "    mov rsi, r12";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e ".Lh_itoa_out:";
      e "    add rsp, 32";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_alloc_raw:";
      e "    mov rcx, [rip + sa_heap_cursor]";
      e "    mov rdx, rcx";
      e "    add rdx, r8";
      e "    add rdx, 8";
      e "    and rdx, -16";
      e "    cmp rdx, 16777216";
      e "    ja .Lh_alloc_raw_fail";
      e "    mov [rip + sa_heap_cursor], rdx";
      e "    lea rax, [rip + sa_heap]";
      e "    add rax, rcx";
      e "    ret";
      e ".Lh_alloc_raw_fail:";
      e "    xor eax, eax";
      e "    ret";
      e ".Lh_send_all:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    xor r14, r14";
      e ".Lh_send_loop:";
      e "    cmp r14, r13";
      e "    jae .Lh_send_ok";
      e "    mov rdi, rbx";
      e "    lea rsi, [r12+r14]";
      e "    mov rdx, r13";
      e "    sub rdx, r14";
      e "    xor r10d, r10d";
      e "    mov eax, 44";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lh_send_fail";
      e "    add r14, rax";
      e "    jmp .Lh_send_loop";
      e ".Lh_send_ok:";
      e "    xor eax, eax";
      e "    jmp .Lh_send_out";
      e ".Lh_send_fail:";
      e "    mov eax, -1";
      e ".Lh_send_out:";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sockaddr:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rcx";
      e "    mov r14, rdx";
      e "    mov qword ptr [rbx], 0";
      e "    mov qword ptr [rbx+8], 0";
      e "    mov word ptr [rbx], 2";
      e "    cmp r13, 9";
      e "    jne .Lh_sa_numeric";
      e "    lea rsi, [rip + sa_h_localhost]";
      e "    mov rdi, r12";
      e "    mov rcx, 9";
      e "    cld";
      e "    repe cmpsb";
      e "    jne .Lh_sa_numeric";
      e "    mov byte ptr [rbx+4], 127";
      e "    jmp .Lh_sa_port";
      e ".Lh_sa_numeric:";
      e "    xor r15, r15";
      e "    xor r8d, r8d";
      e ".Lh_sa_octet:";
      e "    xor edx, edx";
      e "    xor ecx, ecx";
      e ".Lh_sa_digits:";
      e "    cmp r15, r13";
      e "    jae .Lh_sa_octet_done";
      e "    movzx eax, byte ptr [r12+r15]";
      e "    cmp al, 46";
      e "    je .Lh_sa_octet_done";
      e "    cmp al, 48";
      e "    jb .Lh_sa_fail";
      e "    cmp al, 57";
      e "    ja .Lh_sa_fail";
      e "    sub eax, 48";
      e "    imul edx, edx, 10";
      e "    add edx, eax";
      e "    inc r15";
      e "    inc rcx";
      e "    jmp .Lh_sa_digits";
      e ".Lh_sa_octet_done:";
      e "    test rcx, rcx";
      e "    jz .Lh_sa_fail";
      e "    cmp edx, 255";
      e "    ja .Lh_sa_fail";
      e "    lea rax, [rbx+4]";
      e "    mov [rax+r8], dl";
      e "    inc r8d";
      e "    cmp r8d, 4";
      e "    jae .Lh_sa_port";
      e "    cmp r15, r13";
      e "    jae .Lh_sa_fail";
      e "    inc r15";
      e "    jmp .Lh_sa_octet";
      e ".Lh_sa_port:";
      e "    mov rax, r14";
      e "    xchg al, ah";
      e "    mov [rbx+2], ax";
      e "    xor eax, eax";
      e "    jmp .Lh_sa_out";
      e ".Lh_sa_fail:";
      e "    mov eax, 2";
      e ".Lh_sa_out:";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_atoi:";
      e "    xor eax, eax";
      e "    xor r8, r8";
      e ".Lh_atoi_loop:";
      e "    cmp r8, rcx";
      e "    jae .Lh_atoi_out";
      e "    movzx edx, byte ptr [rsi+r8]";
      e "    cmp dl, 48";
      e "    jb .Lh_atoi_out";
      e "    cmp dl, 57";
      e "    ja .Lh_atoi_out";
      e "    sub edx, 48";
      e "    imul rax, rax, 10";
      e "    add rax, rdx";
      e "    inc r8";
      e "    jmp .Lh_atoi_loop";
      e ".Lh_atoi_out:";
      e "    ret";
      e ".Lh_hex:";
      e "    push rbx";
      e "    push r12";
      e "    mov rbx, rdi";
      e "    sub rsp, 32";
      e "    lea r12, [rsp+32]";
      e "    test rax, rax";
      e "    jnz .Lh_hex_loop";
      e "    mov byte ptr [rbx], 48";
      e "    mov eax, 1";
      e "    jmp .Lh_hex_out";
      e ".Lh_hex_loop:";
      e "    test rax, rax";
      e "    jz .Lh_hex_copy";
      e "    mov rcx, rax";
      e "    and ecx, 15";
      e "    shr rax, 4";
      e "    cmp ecx, 10";
      e "    jb .Lh_hex_dig";
      e "    add ecx, 87";
      e "    jmp .Lh_hex_store";
      e ".Lh_hex_dig:";
      e "    add ecx, 48";
      e ".Lh_hex_store:";
      e "    dec r12";
      e "    mov [r12], cl";
      e "    jmp .Lh_hex_loop";
      e ".Lh_hex_copy:";
      e "    lea r8, [rsp+32]";
      e "    mov rax, r8";
      e "    sub rax, r12";
      e "    mov rcx, rax";
      e "    mov rsi, r12";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e ".Lh_hex_out:";
      e "    add rsp, 32";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_append_blob:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, [rbx]";
      e "    mov rax, [rcx]";
      e "    mov [rsp], rax";
      e "    mov r8, rax";
      e "    add r8, r13";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_ab_out";
      e "    mov [rbx], rax";
      e "    mov rcx, [rsp]";
      e "    test rcx, rcx";
      e "    jz .Lh_ab_new";
      e "    mov rsi, r15";
      e "    mov rdi, rax";
      e "    cld";
      e "    rep movsb";
      e ".Lh_ab_new:";
      e "    mov rdi, [rbx]";
      e "    mov rcx, [rsp]";
      e "    add rdi, rcx";
      e "    mov rsi, r12";
      e "    mov rcx, r13";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, [rsp]";
      e "    add rax, r13";
      e "    mov [r14], rax";
      e ".Lh_ab_out:";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_send_chunk:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    sub rsp, 64";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov rax, rdx";
      e "    lea rdi, [rsp]";
      e "    call .Lh_hex";
      e "    mov rdx, rax";
      e "    mov rdi, rbx";
      e "    lea rsi, [rsp]";
      e "    call .Lh_send_all";
      e "    mov rdi, rbx";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov edx, 2";
      e "    call .Lh_send_all";
      e "    mov rdi, rbx";
      e "    mov rsi, r12";
      e "    mov rdx, r13";
      e "    call .Lh_send_all";
      e "    mov rdi, rbx";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov edx, 2";
      e "    call .Lh_send_all";
      e "    add rsp, 64";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_resp_headers:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 512";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r8, 1024";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_rh_fail";
      e "    mov rbx, rax";
      e "    mov [rsp], rax";
      e "    lea rsi, [rip + sa_h_http11pre]";
      e "    mov ecx, 9";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, [r12+8]";
      e "    lea rdi, [rsp+384]";
      e "    call .Lh_itoa";
      e "    mov rcx, rax";
      e "    lea rsi, [rsp+384]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov byte ptr [rbx], 32";
      e "    inc rbx";
      e "    mov rax, [r12+8]";
      e "    cmp rax, 404";
      e "    je .Lh_reason404";
      e "    cmp rax, 500";
      e "    je .Lh_reason500";
      e "    cmp rax, 201";
      e "    je .Lh_reason201";
      e "    cmp rax, 204";
      e "    je .Lh_reason204";
      e "    lea rsi, [rip + sa_h_r_ok]";
      e "    mov ecx, 2";
      e "    jmp .Lh_reason_done";
      e ".Lh_reason404:";
      e "    lea rsi, [rip + sa_h_r_404]";
      e "    mov ecx, 9";
      e "    jmp .Lh_reason_done";
      e ".Lh_reason500:";
      e "    lea rsi, [rip + sa_h_r_500]";
      e "    mov ecx, 21";
      e "    jmp .Lh_reason_done";
      e ".Lh_reason201:";
      e "    lea rsi, [rip + sa_h_r_201]";
      e "    mov ecx, 7";
      e "    jmp .Lh_reason_done";
      e ".Lh_reason204:";
      e "    lea rsi, [rip + sa_h_r_204]";
      e "    mov ecx, 10";
      e ".Lh_reason_done:";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov ecx, 2";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, [r12+64]";
      e "    test rax, rax";
      e "    jz .Lh_rh_noct";
      e "    lea rsi, [rip + sa_h_ct_hdr]";
      e "    mov ecx, 14";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rsi, [r12+56]";
      e "    mov rcx, [r12+64]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov ecx, 2";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e ".Lh_rh_noct:";
      e "    cmp qword ptr [r12+48], 0";
      e "    je .Lh_rh_cl";
      e "    lea rsi, [rip + sa_h_te_chunked]";
      e "    mov ecx, 28";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    jmp .Lh_rh_conn";
      e ".Lh_rh_cl:";
      e "    cmp r13, -1";
      e "    je .Lh_rh_conn";
      e "    lea rsi, [rip + sa_h_cl]";
      e "    mov ecx, 16";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, r13";
      e "    lea rdi, [rsp+384]";
      e "    call .Lh_itoa";
      e "    mov rcx, rax";
      e "    lea rsi, [rsp+384]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov ecx, 2";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e ".Lh_rh_conn:";
      e "    lea rsi, [rip + sa_h_connclose]";
      e "    mov ecx, 21";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rdi, [r12]";
      e "    mov rsi, [rsp]";
      e "    mov rdx, rbx";
      e "    sub rdx, [rsp]";
      e "    call .Lh_send_all";
      e "    test eax, eax";
      e "    jnz .Lh_rh_fail";
      e "    mov qword ptr [r12+16], 1";
      e "    xor eax, eax";
      e "    jmp .Lh_rh_out";
      e ".Lh_rh_fail:";
      e "    mov eax, -1";
      e ".Lh_rh_out:";
      e "    add rsp, 512";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_h_localhost:";
      e "    .byte 108,111,99,97,108,104,111,115,116";
      e "sa_h_crlfcrlf:";
      e "    .byte 13,10,13,10";
      e "sa_h_http11:";
      e "    .byte 32,72,84,84,80,47,49,46,49,13,10,72,111,115,116,58";
      e "    .byte 32";
      e "sa_h_cl:";
      e "    .byte 67,111,110,116,101,110,116,45,76,101,110,103,116,104,58,32";
      e "sa_h_connclose:";
      e "    .byte 67,111,110,110,101,99,116,105,111,110,58,32,99,108,111,115";
      e "    .byte 101,13,10,13,10";
      e "sa_h_te_chunked:";
      e "    .byte 84,114,97,110,115,102,101,114,45,69,110,99,111,100,105,110";
      e "    .byte 103,58,32,99,104,117,110,107,101,100,13,10";
      e "sa_h_te:";
      e "    .byte 116,114,97,110,115,102,101,114,45,101,110,99,111,100,105,110";
      e "    .byte 103";
      e "sa_h_cl_hdr:";
      e "    .byte 99,111,110,116,101,110,116,45,108,101,110,103,116,104";
      e "sa_h_ct_hdr:";
      e "    .byte 67,111,110,116,101,110,116,45,84,121,112,101,58,32";
      e "sa_h_status200:";
      e "    .byte 72,84,84,80,47,49,46,49,32,50,48,48,32,79,75,13";
      e "    .byte 10";
      e "sa_h_status404:";
      e "    .byte 72,84,84,80,47,49,46,49,32,52,48,52,32,78,111,116";
      e "    .byte 32,70,111,117,110,100,13,10";
      e "sa_h_status500:";
      e "    .byte 72,84,84,80,47,49,46,49,32,53,48,48,32,73,110,116";
      e "    .byte 101,114,110,97,108,32,83,101,114,118,101,114,32,69,114,114";
      e "    .byte 111,114,13,10";
      e "sa_h_crlf:";
      e "    .byte 13,10";
      e "sa_h_colonsp:";
      e "    .byte 58,32";
      e "sa_h_sep:";
      e "    .byte 58,47,47";
      e "sa_h_space:";
      e "    .byte 32";
      e "sa_h_slash:";
      e "    .byte 47";
      e "sa_h_m_get:";
      e "    .byte 71,69,84";
      e "sa_h_m_post:";
      e "    .byte 80,79,83,84";
      e "sa_h_m_put:";
      e "    .byte 80,85,84";
      e "sa_h_m_delete:";
      e "    .byte 68,69,76,69,84,69";
      e "sa_h_m_head:";
      e "    .byte 72,69,65,68";
      e "sa_h_m_patch:";
      e "    .byte 80,65,84,67,72";
      e "sa_h_m_options:";
      e "    .byte 79,80,84,73,79,78,83";
      e "sa_h_m_trace:";
      e "    .byte 84,82,65,67,69";
      e "sa_h_m_connect:";
      e "    .byte 67,79,78,78,69,67,84";
      e "sa_h_http11pre:";
      e "    .byte 72,84,84,80,47,49,46,49,32";
      e "sa_h_r_ok:";
      e "    .byte 79,75";
      e "sa_h_r_404:";
      e "    .byte 78,111,116,32,70,111,117,110,100";
      e "sa_h_r_500:";
      e "    .byte 73,110,116,101,114,110,97,108,32,83,101,114,118,101,114,32";
      e "    .byte 69,114,114,111,114";
      e "sa_h_r_201:";
      e "    .byte 67,114,101,97,116,101,100";
      e "sa_h_r_204:";
      e "    .byte 78,111,32,67,111,110,116,101,110,116";
      e "sa_h_finalchunk:";
      e "    .byte 48,13,10,13,10";
  end;
  if (declared "sa_http_client_new" || declared "sa_http_client_free") && not (defined "sa_http_client_new") && not (defined "sa_http_client_free") then begin
      e "sa_http_client_new:";
      e "    mov rax, [rip + sa_hc_next]";
      e "    inc rax";
      e "    mov [rip + sa_hc_next], rax";
      e "    mov rcx, rax";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_hc_used]";
      e "    mov qword ptr [rdx+rcx*8], 1";
      e "    mov [rsi], rax";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_client_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_hc_used]";
      e "    mov qword ptr [rdx+rcx*8], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_http_client_req_new" && not (defined "sa_http_client_req_new") then begin
      e "sa_http_client_req_new:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_hc_used]";
      e "    mov rax, [rdx+rcx*8]";
      e "    test rax, rax";
      e "    jz .Lh_rn_fail";
      e "    cmp r12, 1";
      e "    jb .Lh_rn_fail";
      e "    cmp r12, 9";
      e "    ja .Lh_rn_fail";
      e "    mov rax, [rip + sa_hrq_next]";
      e "    inc rax";
      e "    mov [rip + sa_hrq_next], rax";
      e "    mov [rsp+16], rax";
      e "    mov rcx, rax";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    mov [rsp], rax";
      e "    mov [rax], r12";
      e "    mov [rax+8], r13";
      e "    mov [rax+16], r14";
      e "    mov qword ptr [rax+24], 0";
      e "    mov qword ptr [rax+32], 0";
      e "    mov qword ptr [rax+40], 0";
      e "    mov qword ptr [rax+48], 0";
      e "    mov qword ptr [rax+56], 1";
      e "    mov rax, [rsp+16]";
      e "    mov [r15], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_rn_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_http_client_req_add_header" || declared "sa_http_client_req_set_body" || declared "sa_http_client_req_free") && not (defined "sa_http_client_req_add_header") && not (defined "sa_http_client_req_set_body") && not (defined "sa_http_client_req_free") then begin
      e "sa_http_client_req_add_header:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov [rsp+24], r8";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    cmp qword ptr [rax+56], 0";
      e "    je .Lh_ah_fail";
      e "    mov [rsp], rax";
      e "    lea rdi, [rax+40]";
      e "    mov rsi, r13";
      e "    mov rdx, r14";
      e "    lea rcx, [rax+48]";
      e "    call .Lh_append_blob";
      e "    mov rax, [rsp]";
      e "    lea rdi, [rax+40]";
      e "    lea rsi, [rip + sa_h_colonsp]";
      e "    mov rdx, 2";
      e "    lea rcx, [rax+48]";
      e "    call .Lh_append_blob";
      e "    mov rax, [rsp]";
      e "    lea rdi, [rax+40]";
      e "    mov rsi, r15";
      e "    mov rdx, [rsp+24]";
      e "    lea rcx, [rax+48]";
      e "    call .Lh_append_blob";
      e "    mov rax, [rsp]";
      e "    lea rdi, [rax+40]";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov rdx, 2";
      e "    lea rcx, [rax+48]";
      e "    call .Lh_append_blob";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_ah_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_client_req_set_body:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    cmp qword ptr [rax+56], 0";
      e "    je .Lh_sb_fail";
      e "    mov [rsp], rax";
      e "    mov r8, r14";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_sb_fail";
      e "    mov r10, rax";
      e "    mov rdi, rax";
      e "    mov rsi, r13";
      e "    mov rcx, r14";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, [rsp]";
      e "    mov [rax+24], r10";
      e "    mov [rax+32], r14";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sb_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_client_req_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_reqs]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+56], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_http_client_req_send" && not (defined "sa_http_client_req_send") then begin
      e "sa_http_client_req_send:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 320";
      e "    mov [rsp+8], rsi";
      e "    mov qword ptr [rsp+16], -1";
      e "    mov rax, rdi";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov [rsp], rax";
      e "    mov rbx, rax";
      e "    shl rbx, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rbx, r10";
      e "    cmp qword ptr [rbx+56], 0";
      e "    je .Lh_send_fail2";
      e "    mov rax, [rbx]";
      e "    mov [rsp+136], rax";
      e "    mov rax, [rbx+8]";
      e "    mov [rsp+144], rax";
      e "    mov rax, [rbx+16]";
      e "    mov [rsp+152], rax";
      e "    mov rsi, [rsp+144]";
      e "    mov rcx, [rsp+152]";
      e "    lea rdx, [rip + sa_h_sep]";
      e "    mov r8, 3";
      e "    call .Lh_find_sub";
      e "    cmp rax, -1";
      e "    je .Lh_send_fail2";
      e "    cmp rax, 4";
      e "    jne .Lh_send_fail2";
      e "    mov rax, [rsp+144]";
      e "    mov eax, [rax]";
      e "    cmp eax, 0x70747468";
      e "    jne .Lh_send_fail2";
      e "    mov r12, [rsp+144]";
      e "    add r12, 7";
      e "    mov r13, [rsp+152]";
      e "    sub r13, 7";
      e "    mov rsi, r12";
      e "    mov rcx, r13";
      e "    lea rdx, [rip + sa_h_slash]";
      e "    mov r8, 1";
      e "    call .Lh_find_sub";
      e "    cmp rax, -1";
      e "    je .Lh_send_nopath";
      e "    mov [rsp+72], r12";
      e "    mov [rsp+80], rax";
      e "    mov rax, r12";
      e "    add rax, [rsp+80]";
      e "    mov [rsp+96], rax";
      e "    mov rax, r13";
      e "    sub rax, [rsp+80]";
      e "    mov [rsp+104], rax";
      e "    jmp .Lh_send_authdone";
      e ".Lh_send_nopath:";
      e "    mov [rsp+72], r12";
      e "    mov [rsp+80], r13";
      e "    lea rax, [rip + sa_h_slash]";
      e "    mov [rsp+96], rax";
      e "    mov qword ptr [rsp+104], 1";
      e ".Lh_send_authdone:";
      e "    mov rax, [rsp+72]";
      e "    mov [rsp+112], rax";
      e "    mov rax, [rsp+80]";
      e "    mov [rsp+120], rax";
      e "    mov r12, [rsp+72]";
      e "    mov r13, [rsp+80]";
      e "    xor r14, r14";
      e "    mov qword ptr [rsp+88], 80";
      e ".Lh_send_scanport:";
      e "    cmp r14, r13";
      e "    jae .Lh_send_portdone";
      e "    cmp byte ptr [r12+r14], 58";
      e "    je .Lh_send_portfound";
      e "    inc r14";
      e "    jmp .Lh_send_scanport";
      e ".Lh_send_portfound:";
      e "    mov [rsp+80], r14";
      e "    lea rsi, [r12+r14+1]";
      e "    mov rcx, r13";
      e "    sub rcx, r14";
      e "    dec rcx";
      e "    call .Lh_atoi";
      e "    test rax, rax";
      e "    jz .Lh_send_portdone";
      e "    mov [rsp+88], rax";
      e ".Lh_send_portdone:";
      e "    mov edi, 2";
      e "    mov esi, 1";
      e "    xor edx, edx";
      e "    mov eax, 41";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_send_fail2";
      e "    mov [rsp+16], rax";
      e "    lea rdi, [rsp+256]";
      e "    mov rsi, [rsp+72]";
      e "    mov rcx, [rsp+80]";
      e "    mov rdx, [rsp+88]";
      e "    call .Lh_sockaddr";
      e "    cmp eax, 0";
      e "    jne .Lh_send_failclose";
      e "    mov rdi, [rsp+16]";
      e "    lea rsi, [rsp+256]";
      e "    mov edx, 16";
      e "    mov eax, 42";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_send_failclose";
      e "    mov r8, 32768";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_send_failclose";
      e "    mov [rsp+128], rax";
      e "    mov rbx, rax";
      e "    mov rax, [rsp+136]";
      e "    cmp rax, 2";
      e "    je .Lh_m_post";
      e "    cmp rax, 3";
      e "    je .Lh_m_put";
      e "    cmp rax, 4";
      e "    je .Lh_m_delete";
      e "    cmp rax, 5";
      e "    je .Lh_m_head";
      e "    cmp rax, 6";
      e "    je .Lh_m_patch";
      e "    cmp rax, 7";
      e "    je .Lh_m_options";
      e "    cmp rax, 8";
      e "    je .Lh_m_trace";
      e "    cmp rax, 9";
      e "    je .Lh_m_connect";
      e "    lea rsi, [rip + sa_h_m_get]";
      e "    mov ecx, 3";
      e "    jmp .Lh_m_done";
      e ".Lh_m_post:";
      e "    lea rsi, [rip + sa_h_m_post]";
      e "    mov ecx, 4";
      e "    jmp .Lh_m_done";
      e ".Lh_m_put:";
      e "    lea rsi, [rip + sa_h_m_put]";
      e "    mov ecx, 3";
      e "    jmp .Lh_m_done";
      e ".Lh_m_delete:";
      e "    lea rsi, [rip + sa_h_m_delete]";
      e "    mov ecx, 6";
      e "    jmp .Lh_m_done";
      e ".Lh_m_head:";
      e "    lea rsi, [rip + sa_h_m_head]";
      e "    mov ecx, 4";
      e "    jmp .Lh_m_done";
      e ".Lh_m_patch:";
      e "    lea rsi, [rip + sa_h_m_patch]";
      e "    mov ecx, 5";
      e "    jmp .Lh_m_done";
      e ".Lh_m_options:";
      e "    lea rsi, [rip + sa_h_m_options]";
      e "    mov ecx, 7";
      e "    jmp .Lh_m_done";
      e ".Lh_m_trace:";
      e "    lea rsi, [rip + sa_h_m_trace]";
      e "    mov ecx, 5";
      e "    jmp .Lh_m_done";
      e ".Lh_m_connect:";
      e "    lea rsi, [rip + sa_h_m_connect]";
      e "    mov ecx, 7";
      e ".Lh_m_done:";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_space]";
      e "    mov ecx, 1";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rsi, [rsp+96]";
      e "    mov rcx, [rsp+104]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_http11]";
      e "    mov ecx, 17";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rsi, [rsp+112]";
      e "    mov rcx, [rsp+120]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov ecx, 2";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, [rsp]";
      e "    mov rax, rax";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    mov rcx, [rax+48]";
      e "    test rcx, rcx";
      e "    jz .Lh_nohdrs";
      e "    mov rsi, [rax+40]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e ".Lh_nohdrs:";
      e "    lea rsi, [rip + sa_h_cl]";
      e "    mov ecx, 16";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, [rsp]";
      e "    mov rax, rax";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    mov rax, [rax+32]";
      e "    lea rdi, [rsp+272]";
      e "    call .Lh_itoa";
      e "    mov rcx, rax";
      e "    lea rsi, [rsp+272]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_crlf]";
      e "    mov ecx, 2";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    lea rsi, [rip + sa_h_connclose]";
      e "    mov ecx, 21";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e "    mov rax, [rsp]";
      e "    mov rax, rax";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_reqs]";
      e "    add rax, r10";
      e "    mov rcx, [rax+32]";
      e "    test rcx, rcx";
      e "    jz .Lh_nobody";
      e "    mov rsi, [rax+24]";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, rdi";
      e ".Lh_nobody:";
      e "    mov rdi, [rsp+16]";
      e "    mov rsi, [rsp+128]";
      e "    mov rdx, rbx";
      e "    sub rdx, [rsp+128]";
      e "    call .Lh_send_all";
      e "    cmp eax, 0";
      e "    jne .Lh_send_failclose";
      e "    mov r8, 262144";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_send_failclose";
      e "    mov r12, rax";
      e "    mov [rsp+24], rax";
      e "    mov qword ptr [rsp+32], 0";
      e "    mov qword ptr [rsp+40], -1";
      e "    mov qword ptr [rsp+56], -1";
      e "    mov qword ptr [rsp+64], 0";
      e ".Lh_recv_loop:";
      e "    mov rax, [rsp+32]";
      e "    cmp rax, 253952";
      e "    jae .Lh_recv_done";
      e "    mov rdi, [rsp+16]";
      e "    lea rsi, [r12+rax]";
      e "    mov rdx, 262144";
      e "    sub rdx, rax";
      e "    cmp rdx, 8192";
      e "    jbe .Lh_recv_go";
      e "    mov edx, 8192";
      e ".Lh_recv_go:";
      e "    xor r10d, r10d";
      e "    xor r8d, r8d";
      e "    xor r9d, r9d";
      e "    mov eax, 45";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lh_recv_eof";
      e "    add [rsp+32], rax";
      e "    cmp qword ptr [rsp+40], -1";
      e "    jne .Lh_recv_havehdr";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+32]";
      e "    lea rdx, [rip + sa_h_crlfcrlf]";
      e "    mov r8, 4";
      e "    call .Lh_find_sub";
      e "    cmp rax, -1";
      e "    je .Lh_recv_loop";
      e "    add rax, 4";
      e "    mov [rsp+40], rax";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    lea rdx, [rip + sa_h_cl_hdr]";
      e "    mov r8, 14";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_recv_cldone";
      e "    mov rsi, rax";
      e "    mov rcx, r9";
      e "    call .Lh_atoi";
      e "    mov [rsp+56], rax";
      e ".Lh_recv_cldone:";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    lea rdx, [rip + sa_h_te]";
      e "    mov r8, 17";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_recv_havehdr";
      e "    xor ecx, ecx";
      e ".Lh_recv_tescan:";
      e "    cmp rcx, r9";
      e "    jae .Lh_recv_havehdr";
      e "    movzx edx, byte ptr [rax+rcx]";
      e "    cmp dl, 99";
      e "    je .Lh_recv_ischunked";
      e "    cmp dl, 67";
      e "    je .Lh_recv_ischunked";
      e "    inc rcx";
      e "    jmp .Lh_recv_tescan";
      e ".Lh_recv_ischunked:";
      e "    mov qword ptr [rsp+64], 1";
      e ".Lh_recv_havehdr:";
      e "    cmp qword ptr [rsp+64], 0";
      e "    jne .Lh_recv_checkchunked";
      e "    cmp qword ptr [rsp+56], -1";
      e "    je .Lh_recv_loop";
      e "    mov rax, [rsp+32]";
      e "    sub rax, [rsp+40]";
      e "    cmp rax, [rsp+56]";
      e "    jb .Lh_recv_loop";
      e "    jmp .Lh_recv_done";
      e ".Lh_recv_eof:";
      e "    cmp qword ptr [rsp+40], -1";
      e "    je .Lh_send_failclose";
      e "    jmp .Lh_recv_done";
      e ".Lh_recv_checkchunked:";
      e "    mov r8, [rsp+40]";
      e ".Lh_cc_loop:";
      e "    cmp r8, [rsp+32]";
      e "    jae .Lh_recv_loop";
      e "    mov r10, r8";
      e "    xor r9, r9";
      e ".Lh_cc_hex:";
      e "    cmp r10, [rsp+32]";
      e "    jae .Lh_recv_loop";
      e "    movzx eax, byte ptr [r12+r10]";
      e "    cmp al, 13";
      e "    je .Lh_cc_sizedone";
      e "    cmp al, 48";
      e "    jb .Lh_recv_loop";
      e "    cmp al, 57";
      e "    jbe .Lh_cc_digit";
      e "    cmp al, 97";
      e "    jb .Lh_cc_upchk";
      e "    cmp al, 102";
      e "    ja .Lh_recv_loop";
      e "    sub eax, 87";
      e "    jmp .Lh_cc_acc";
      e ".Lh_cc_upchk:";
      e "    cmp al, 65";
      e "    jb .Lh_recv_loop";
      e "    cmp al, 70";
      e "    ja .Lh_recv_loop";
      e "    sub eax, 55";
      e "    jmp .Lh_cc_acc";
      e ".Lh_cc_digit:";
      e "    sub eax, 48";
      e ".Lh_cc_acc:";
      e "    imul r9, r9, 16";
      e "    add r9, rax";
      e "    inc r10";
      e "    jmp .Lh_cc_hex";
      e ".Lh_cc_sizedone:";
      e "    test r9, r9";
      e "    jz .Lh_recv_done";
      e "    mov rax, r10";
      e "    add rax, 4";
      e "    add rax, r9";
      e "    cmp rax, [rsp+32]";
      e "    ja .Lh_recv_loop";
      e "    mov r8, rax";
      e "    jmp .Lh_cc_loop";
      e ".Lh_recv_done:";
      e "    cmp qword ptr [rsp+40], -1";
      e "    je .Lh_send_failclose";
      e "    xor r8, r8";
      e ".Lh_status_scan:";
      e "    cmp r8, [rsp+32]";
      e "    jae .Lh_status_done";
      e "    cmp byte ptr [r12+r8], 32";
      e "    je .Lh_status_found";
      e "    inc r8";
      e "    jmp .Lh_status_scan";
      e ".Lh_status_found:";
      e "    lea rsi, [r12+r8]";
      e "    inc rsi";
      e "    mov rcx, [rsp+32]";
      e "    sub rcx, r8";
      e "    call .Lh_atoi";
      e "    mov [rsp+48], rax";
      e ".Lh_status_done:";
      e "    mov r13, [rsp+40]";
      e "    mov r14, [rsp+32]";
      e "    sub r14, r13";
      e "    cmp qword ptr [rsp+64], 0";
      e "    je .Lh_body_cl";
      e "    mov r8, r13";
      e "    mov r15, r13";
      e ".Lh_dec_loop:";
      e "    mov r10, r8";
      e "    xor r9, r9";
      e ".Lh_dec_hex:";
      e "    movzx eax, byte ptr [r12+r10]";
      e "    cmp al, 13";
      e "    je .Lh_dec_sizedone";
      e "    cmp al, 48";
      e "    jb .Lh_dec_fail";
      e "    cmp al, 57";
      e "    jbe .Lh_dec_digit";
      e "    cmp al, 97";
      e "    jb .Lh_dec_upchk";
      e "    cmp al, 102";
      e "    ja .Lh_dec_fail";
      e "    sub eax, 87";
      e "    jmp .Lh_dec_acc";
      e ".Lh_dec_upchk:";
      e "    cmp al, 70";
      e "    ja .Lh_dec_fail";
      e "    sub eax, 55";
      e "    jmp .Lh_dec_acc";
      e ".Lh_dec_digit:";
      e "    sub eax, 48";
      e ".Lh_dec_acc:";
      e "    imul r9, r9, 16";
      e "    add r9, rax";
      e "    inc r10";
      e "    jmp .Lh_dec_hex";
      e ".Lh_dec_sizedone:";
      e "    test r9, r9";
      e "    jz .Lh_dec_done";
      e "    lea rsi, [r12+r10]";
      e "    add rsi, 2";
      e "    lea rdi, [r12+r15]";
      e "    mov rcx, r9";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, r10";
      e "    add rax, 2";
      e "    add rax, r9";
      e "    add rax, 2";
      e "    mov r8, rax";
      e "    add r15, r9";
      e "    jmp .Lh_dec_loop";
      e ".Lh_dec_done:";
      e "    mov r14, r15";
      e "    sub r14, r13";
      e "    jmp .Lh_body_store";
      e ".Lh_dec_fail:";
      e "    mov r14, 0";
      e "    jmp .Lh_body_store";
      e ".Lh_body_cl:";
      e "    cmp qword ptr [rsp+56], -1";
      e "    je .Lh_body_store";
      e "    mov rax, [rsp+56]";
      e "    cmp rax, r14";
      e "    jbe .Lh_body_uselen";
      e "    mov rax, r14";
      e ".Lh_body_uselen:";
      e "    mov r14, rax";
      e ".Lh_body_store:";
      e "    mov rax, [rip + sa_hp_next]";
      e "    inc rax";
      e "    mov [rip + sa_hp_next], rax";
      e "    mov [rsp+160], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rax, rax";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_resps]";
      e "    add rax, r10";
      e "    mov rcx, [rsp+48]";
      e "    mov [rax], rcx";
      e "    mov rcx, r12";
      e "    add rcx, r13";
      e "    mov [rax+8], rcx";
      e "    mov [rax+16], r14";
      e "    mov [rax+24], r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    mov [rax+32], rcx";
      e "    mov qword ptr [rax+56], 1";
      e "    mov rcx, [rsp+8]";
      e "    mov rax, [rsp+160]";
      e "    mov [rcx], rax";
      e "    mov rdi, [rsp+16]";
      e "    cmp rdi, 0";
      e "    jl .Lh_send_ok0";
      e "    mov eax, 3";
      e "    syscall";
      e ".Lh_send_ok0:";
      e "    xor eax, eax";
      e "    add rsp, 320";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_send_failclose:";
      e "    mov rdi, [rsp+16]";
      e "    cmp rdi, 0";
      e "    jl .Lh_send_fail2";
      e "    mov eax, 3";
      e "    syscall";
      e ".Lh_send_fail2:";
      e "    mov eax, 2";
      e "    add rsp, 320";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_http_client_resp_status" || declared "sa_http_client_resp_body_ptr" || declared "sa_http_client_resp_body_len" || declared "sa_http_client_resp_free" || declared "sa_http_client_resp_get_header" || declared "sa_http_client_resp_body_reader" || declared "sa_http_client_resp_read_chunk" || declared "sa_http_client_body_reader_free") && not (defined "sa_http_client_resp_status") && not (defined "sa_http_client_resp_body_ptr") && not (defined "sa_http_client_resp_body_len") && not (defined "sa_http_client_resp_free") && not (defined "sa_http_client_resp_get_header") && not (defined "sa_http_client_resp_body_reader") && not (defined "sa_http_client_resp_read_chunk") && not (defined "sa_http_client_body_reader_free") then begin
      e "sa_http_client_resp_status:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_resps]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+56], 0";
      e "    je .Lh_rs_zero";
      e "    mov rax, [rdx]";
      e "    ret";
      e ".Lh_rs_zero:";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_client_resp_body_ptr:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_resps]";
      e "    add rdx, rax";
      e "    mov rax, [rdx+8]";
      e "    ret";
      e "sa_http_client_resp_body_len:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_resps]";
      e "    add rdx, rax";
      e "    mov rax, [rdx+16]";
      e "    ret";
      e "sa_http_client_resp_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_resps]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+56], 0";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_client_resp_get_header:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov [rsp+24], r8";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_resps]";
      e "    add rax, r10";
      e "    cmp qword ptr [rax+56], 0";
      e "    je .Lh_gh_fail";
      e "    mov rsi, [rax+24]";
      e "    mov rcx, [rax+32]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_gh_fail";
      e "    mov [r15], rax";
      e "    mov rax, [rsp+24]";
      e "    mov [rax], r9";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_gh_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_client_resp_body_reader:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rdx, [rip + sa_http_resps]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+56], 0";
      e "    je .Lh_br_fail";
      e "    mov [rsp], rcx";
      e "    mov rax, [rip + sa_hrd_next]";
      e "    inc rax";
      e "    mov [rip + sa_hrd_next], rax";
      e "    mov [rsp+8], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rax, rax";
      e "    shl rax, 5";
      e "    lea r10, [rip + sa_http_readers]";
      e "    add rax, r10";
      e "    mov rcx, [rsp]";
      e "    mov [rax], rcx";
      e "    mov qword ptr [rax+8], 0";
      e "    mov qword ptr [rax+16], 1";
      e "    mov rax, [rsp+8]";
      e "    mov [r13], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_br_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_client_resp_read_chunk:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov [rsp+24], r8";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 5";
      e "    lea r10, [rip + sa_http_readers]";
      e "    add rax, r10";
      e "    cmp qword ptr [rax+16], 0";
      e "    je .Lh_rc_fail";
      e "    mov [rsp], rax";
      e "    mov rax, [rax]";
      e "    mov rax, rax";
      e "    shl rax, 6";
      e "    lea r10, [rip + sa_http_resps]";
      e "    add rax, r10";
      e "    mov [rsp+8], rax";
      e "    mov rbx, [rsp]";
      e "    mov rcx, [rax+16]";
      e "    mov rdx, [rbx+8]";
      e "    mov r8, rcx";
      e "    sub r8, rdx";
      e "    cmp r8, r14";
      e "    jbe .Lh_rc_haven";
      e "    mov r8, r14";
      e ".Lh_rc_haven:";
      e "    test r8, r8";
      e "    jz .Lh_rc_store";
      e "    mov rax, [rsp+8]";
      e "    mov rsi, [rax+8]";
      e "    add rsi, rdx";
      e "    mov rdi, r13";
      e "    mov rcx, r8";
      e "    cld";
      e "    rep movsb";
      e "    mov rbx, [rsp]";
      e "    add [rbx+8], r8";
      e ".Lh_rc_store:";
      e "    mov [r15], r8";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_rc_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_client_body_reader_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 5";
      e "    lea rdx, [rip + sa_http_readers]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+16], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if (declared "sa_http_server_new" || declared "sa_http_server_start" || declared "sa_http_server_free") && not (defined "sa_http_server_new") && not (defined "sa_http_server_start") && not (defined "sa_http_server_free") then begin
      e "sa_http_server_new:";
      e "    mov rax, [rip + sa_hs_next]";
      e "    inc rax";
      e "    mov [rip + sa_hs_next], rax";
      e "    mov rcx, rax";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    lea rdx, [rip + sa_hs_servers]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx], -1";
      e "    mov qword ptr [rdx+8], 1";
      e "    mov rax, [rip + sa_hs_next]";
      e "    mov [rdi], rax";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_server_start:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 64";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    lea rdx, [rip + sa_hs_servers]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+8], 0";
      e "    je .Lh_sv_fail";
      e "    mov [rsp], rdx";
      e "    mov edi, 2";
      e "    mov esi, 1";
      e "    xor edx, edx";
      e "    mov eax, 41";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_sv_fail";
      e "    mov rbx, rax";
      e "    mov qword ptr [rsp+48], 1";
      e "    mov rdi, rax";
      e "    mov esi, 1";
      e "    mov edx, 2";
      e "    lea r10, [rsp+48]";
      e "    mov r8d, 8";
      e "    mov eax, 54";
      e "    syscall";
      e "    lea rdi, [rsp+32]";
      e "    mov rsi, r13";
      e "    mov rcx, r14";
      e "    mov rdx, r15";
      e "    call .Lh_sockaddr";
      e "    cmp eax, 0";
      e "    jne .Lh_sv_closefail";
      e "    mov rdi, rbx";
      e "    lea rsi, [rsp+32]";
      e "    mov edx, 16";
      e "    mov eax, 49";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_sv_closefail";
      e "    mov rdi, rbx";
      e "    mov esi, 16";
      e "    mov eax, 50";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_sv_closefail";
      e "    mov rdx, [rsp]";
      e "    mov [rdx], rbx";
      e "    xor eax, eax";
      e "    add rsp, 64";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sv_closefail:";
      e "    mov rdi, rbx";
      e "    mov eax, 3";
      e "    syscall";
      e ".Lh_sv_fail:";
      e "    mov eax, 2";
      e "    add rsp, 64";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    lea rdx, [rip + sa_hs_servers]";
      e "    add rdx, rax";
      e "    mov rdi, [rdx]";
      e "    cmp rdi, 0";
      e "    jl .Lh_svfree_done";
      e "    mov eax, 3";
      e "    syscall";
      e ".Lh_svfree_done:";
      e "    mov qword ptr [rdx+8], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_http_server_accept" && not (defined "sa_http_server_accept") then begin
      e "sa_http_server_accept:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 320";
      e "    mov [rsp+8], rsi";
      e "    mov qword ptr [rsp+16], -1";
      e "    mov rax, rdi";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rax, rax";
      e "    shl rax, 4";
      e "    lea rax, [rax]";
      e "    lea rdx, [rip + sa_hs_servers]";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    lea rdx, [rip + sa_hs_servers]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+8], 0";
      e "    je .Lh_acc_fail2";
      e "    mov rdi, [rdx]";
      e "    cmp rdi, 0";
      e "    jl .Lh_acc_fail2";
      e "    lea rsi, [rsp+256]";
      e "    lea rdx, [rsp+272]";
      e "    mov qword ptr [rsp+272], 16";
      e "    mov eax, 43";
      e "    syscall";
      e "    test rax, rax";
      e "    js .Lh_acc_fail2";
      e "    mov [rsp+16], rax";
      e "    mov r8, 262144";
      e "    call .Lh_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lh_acc_failclose";
      e "    mov r12, rax";
      e "    mov [rsp+24], rax";
      e "    mov qword ptr [rsp+32], 0";
      e "    mov qword ptr [rsp+40], -1";
      e "    mov qword ptr [rsp+56], -1";
      e "    mov qword ptr [rsp+64], 0";
      e ".Lh_acc_recvloop:";
      e "    mov rax, [rsp+32]";
      e "    cmp rax, 253952";
      e "    jae .Lh_acc_recvdone";
      e "    mov rdi, [rsp+16]";
      e "    lea rsi, [r12+rax]";
      e "    mov rdx, 262144";
      e "    sub rdx, rax";
      e "    cmp rdx, 8192";
      e "    jbe .Lh_acc_go";
      e "    mov edx, 8192";
      e ".Lh_acc_go:";
      e "    xor r10d, r10d";
      e "    xor r8d, r8d";
      e "    xor r9d, r9d";
      e "    mov eax, 45";
      e "    syscall";
      e "    test rax, rax";
      e "    jle .Lh_acc_eof";
      e "    add [rsp+32], rax";
      e "    cmp qword ptr [rsp+40], -1";
      e "    jne .Lh_acc_havehdr";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+32]";
      e "    lea rdx, [rip + sa_h_crlfcrlf]";
      e "    mov r8, 4";
      e "    call .Lh_find_sub";
      e "    cmp rax, -1";
      e "    je .Lh_acc_recvloop";
      e "    add rax, 4";
      e "    mov [rsp+40], rax";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    lea rdx, [rip + sa_h_cl_hdr]";
      e "    mov r8, 14";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_acc_cldone";
      e "    mov rsi, rax";
      e "    mov rcx, r9";
      e "    call .Lh_atoi";
      e "    mov [rsp+56], rax";
      e ".Lh_acc_cldone:";
      e "    mov rsi, r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    lea rdx, [rip + sa_h_te]";
      e "    mov r8, 17";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_acc_havehdr";
      e "    xor ecx, ecx";
      e ".Lh_acc_tescan:";
      e "    cmp rcx, r9";
      e "    jae .Lh_acc_havehdr";
      e "    movzx edx, byte ptr [rax+rcx]";
      e "    cmp dl, 99";
      e "    je .Lh_acc_ischunked";
      e "    cmp dl, 67";
      e "    je .Lh_acc_ischunked";
      e "    inc rcx";
      e "    jmp .Lh_acc_tescan";
      e ".Lh_acc_ischunked:";
      e "    mov qword ptr [rsp+64], 1";
      e ".Lh_acc_havehdr:";
      e "    cmp qword ptr [rsp+64], 0";
      e "    jne .Lh_acc_checkchunked";
      e "    cmp qword ptr [rsp+56], -1";
      e "    je .Lh_acc_recvdone";
      e "    mov rax, [rsp+32]";
      e "    sub rax, [rsp+40]";
      e "    cmp rax, [rsp+56]";
      e "    jb .Lh_acc_recvloop";
      e "    jmp .Lh_acc_recvdone";
      e ".Lh_acc_eof:";
      e "    cmp qword ptr [rsp+40], -1";
      e "    je .Lh_acc_failclose";
      e "    jmp .Lh_acc_recvdone";
      e ".Lh_acc_checkchunked:";
      e "    mov r8, [rsp+40]";
      e ".Lh_acc_cc_loop:";
      e "    cmp r8, [rsp+32]";
      e "    jae .Lh_acc_recvloop";
      e "    mov r10, r8";
      e "    xor r9, r9";
      e ".Lh_acc_cc_hex:";
      e "    cmp r10, [rsp+32]";
      e "    jae .Lh_acc_recvloop";
      e "    movzx eax, byte ptr [r12+r10]";
      e "    cmp al, 13";
      e "    je .Lh_acc_cc_sizedone";
      e "    cmp al, 48";
      e "    jb .Lh_acc_recvloop";
      e "    cmp al, 57";
      e "    jbe .Lh_acc_cc_digit";
      e "    cmp al, 97";
      e "    jb .Lh_acc_cc_upchk";
      e "    cmp al, 102";
      e "    ja .Lh_acc_recvloop";
      e "    sub eax, 87";
      e "    jmp .Lh_acc_cc_acc";
      e ".Lh_acc_cc_upchk:";
      e "    cmp al, 65";
      e "    jb .Lh_acc_recvloop";
      e "    cmp al, 70";
      e "    ja .Lh_acc_recvloop";
      e "    sub eax, 55";
      e "    jmp .Lh_acc_cc_acc";
      e ".Lh_acc_cc_digit:";
      e "    sub eax, 48";
      e ".Lh_acc_cc_acc:";
      e "    imul r9, r9, 16";
      e "    add r9, rax";
      e "    inc r10";
      e "    jmp .Lh_acc_cc_hex";
      e ".Lh_acc_cc_sizedone:";
      e "    test r9, r9";
      e "    jz .Lh_acc_recvdone";
      e "    mov rax, r10";
      e "    add rax, 4";
      e "    add rax, r9";
      e "    cmp rax, [rsp+32]";
      e "    ja .Lh_acc_recvloop";
      e "    mov r8, rax";
      e "    jmp .Lh_acc_cc_loop";
      e ".Lh_acc_recvdone:";
      e "    cmp qword ptr [rsp+40], -1";
      e "    je .Lh_acc_failclose";
      e "    mov r13, [rsp+40]";
      e "    mov r14, [rsp+32]";
      e "    sub r14, r13";
      e "    cmp qword ptr [rsp+64], 0";
      e "    je .Lh_acc_body_cl";
      e "    mov r8, r13";
      e "    mov r15, r13";
      e ".Lh_acc_dec_loop:";
      e "    mov r10, r8";
      e "    xor r9, r9";
      e ".Lh_acc_dec_hex:";
      e "    movzx eax, byte ptr [r12+r10]";
      e "    cmp al, 13";
      e "    je .Lh_acc_dec_sizedone";
      e "    cmp al, 48";
      e "    jb .Lh_acc_dec_fail";
      e "    cmp al, 57";
      e "    jbe .Lh_acc_dec_digit";
      e "    cmp al, 97";
      e "    jb .Lh_acc_dec_upchk";
      e "    cmp al, 102";
      e "    ja .Lh_acc_dec_fail";
      e "    sub eax, 87";
      e "    jmp .Lh_acc_dec_acc";
      e ".Lh_acc_dec_upchk:";
      e "    cmp al, 70";
      e "    ja .Lh_acc_dec_fail";
      e "    sub eax, 55";
      e "    jmp .Lh_acc_dec_acc";
      e ".Lh_acc_dec_digit:";
      e "    sub eax, 48";
      e ".Lh_acc_dec_acc:";
      e "    imul r9, r9, 16";
      e "    add r9, rax";
      e "    inc r10";
      e "    jmp .Lh_acc_dec_hex";
      e ".Lh_acc_dec_sizedone:";
      e "    test r9, r9";
      e "    jz .Lh_acc_dec_done";
      e "    lea rsi, [r12+r10]";
      e "    add rsi, 2";
      e "    lea rdi, [r12+r15]";
      e "    mov rcx, r9";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, r10";
      e "    add rax, 2";
      e "    add rax, r9";
      e "    add rax, 2";
      e "    mov r8, rax";
      e "    add r15, r9";
      e "    jmp .Lh_acc_dec_loop";
      e ".Lh_acc_dec_done:";
      e "    mov r14, r15";
      e "    sub r14, r13";
      e "    jmp .Lh_acc_store";
      e ".Lh_acc_dec_fail:";
      e "    mov r14, 0";
      e "    jmp .Lh_acc_store";
      e ".Lh_acc_body_cl:";
      e "    cmp qword ptr [rsp+56], -1";
      e "    je .Lh_acc_body_zero";
      e "    mov rax, [rsp+56]";
      e "    cmp rax, r14";
      e "    jbe .Lh_acc_body_uselen";
      e "    mov rax, r14";
      e ".Lh_acc_body_uselen:";
      e "    mov r14, rax";
      e "    jmp .Lh_acc_store";
      e ".Lh_acc_body_zero:";
      e "    xor r14, r14";
      e ".Lh_acc_store:";
      e "    xor r8, r8";
      e ".Lh_acc_mscan:";
      e "    cmp byte ptr [r12+r8], 32";
      e "    je .Lh_acc_mfound";
      e "    inc r8";
      e "    cmp r8, [rsp+32]";
      e "    jae .Lh_acc_failclose";
      e "    jmp .Lh_acc_mscan";
      e ".Lh_acc_mfound:";
      e "    mov r9, r8";
      e "    inc r9";
      e "    mov r10, r9";
      e ".Lh_acc_pscan:";
      e "    cmp byte ptr [r12+r10], 32";
      e "    je .Lh_acc_pfound";
      e "    inc r10";
      e "    cmp r10, [rsp+32]";
      e "    jae .Lh_acc_failclose";
      e "    jmp .Lh_acc_pscan";
      e ".Lh_acc_pfound:";
      e "    mov [rsp+144], r9";
      e "    mov [rsp+152], r10";
      e "    sub [rsp+152], r9";
      e "    mov [rsp+160], r8";
      e "    xor r11, r11";
      e ".Lh_acc_qscan:";
      e "    cmp r11, [rsp+152]";
      e "    jae .Lh_acc_store2";
      e "    mov rax, [rsp+144]";
      e "    add rax, r11";
      e "    cmp byte ptr [r12+rax], 63";
      e "    je .Lh_acc_qfound";
      e "    inc r11";
      e "    jmp .Lh_acc_qscan";
      e ".Lh_acc_qfound:";
      e "    mov [rsp+152], r11";
      e ".Lh_acc_store2:";
      e "    mov rax, [rip + sa_hq_next]";
      e "    inc rax";
      e "    mov [rip + sa_hq_next], rax";
      e "    mov [rsp+168], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rbx, rax";
      e "    shl rbx, 4";
      e "    shl rax, 6";
      e "    add rax, rbx";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    mov rcx, [rsp+16]";
      e "    mov [rdx+rax], rcx";
      e "    mov rcx, r12";
      e "    mov [rdx+rax+8], rcx";
      e "    mov rcx, [rsp+160]";
      e "    mov [rdx+rax+16], rcx";
      e "    mov rcx, r12";
      e "    add rcx, [rsp+144]";
      e "    mov [rdx+rax+24], rcx";
      e "    mov rcx, [rsp+152]";
      e "    mov [rdx+rax+32], rcx";
      e "    mov [rdx+rax+40], r12";
      e "    mov rcx, [rsp+40]";
      e "    sub rcx, 4";
      e "    mov [rdx+rax+48], rcx";
      e "    mov rcx, r12";
      e "    add rcx, r13";
      e "    mov [rdx+rax+56], rcx";
      e "    mov [rdx+rax+64], r14";
      e "    mov qword ptr [rdx+rax+72], 1";
      e "    mov rcx, [rsp+8]";
      e "    mov rax, [rsp+168]";
      e "    mov [rcx], rax";
      e "    xor eax, eax";
      e "    add rsp, 320";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_acc_failclose:";
      e "    mov rdi, [rsp+16]";
      e "    cmp rdi, 0";
      e "    jl .Lh_acc_fail2";
      e "    mov eax, 3";
      e "    syscall";
      e ".Lh_acc_fail2:";
      e "    mov eax, 2";
      e "    add rsp, 320";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_http_server_req_get_method" || declared "sa_http_server_req_get_path" || declared "sa_http_server_req_get_body" || declared "sa_http_server_req_get_header" || declared "sa_http_server_req_free") && not (defined "sa_http_server_req_get_method") && not (defined "sa_http_server_req_get_path") && not (defined "sa_http_server_req_get_body") && not (defined "sa_http_server_req_get_header") && not (defined "sa_http_server_req_free") then begin
      e "sa_http_server_req_get_method:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov [rsp], rsi";
      e "    mov [rsp+8], rdx";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_sqfield_fail_sa_http_server_req_get_method";
      e "    mov rax, [rdx+8]";
      e "    mov rcx, [rsp]";
      e "    mov [rcx], rax";
      e "    mov rax, [rdx+16]";
      e "    mov rcx, [rsp+8]";
      e "    mov [rcx], rax";
      e "    xor eax, eax";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sqfield_fail_sa_http_server_req_get_method:";
      e "    mov eax, 2";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_req_get_path:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov [rsp], rsi";
      e "    mov [rsp+8], rdx";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_sqfield_fail_sa_http_server_req_get_path";
      e "    mov rax, [rdx+24]";
      e "    mov rcx, [rsp]";
      e "    mov [rcx], rax";
      e "    mov rax, [rdx+32]";
      e "    mov rcx, [rsp+8]";
      e "    mov [rcx], rax";
      e "    xor eax, eax";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sqfield_fail_sa_http_server_req_get_path:";
      e "    mov eax, 2";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_req_get_body:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 16";
      e "    mov [rsp], rsi";
      e "    mov [rsp+8], rdx";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_sqfield_fail_sa_http_server_req_get_body";
      e "    mov rax, [rdx+56]";
      e "    mov rcx, [rsp]";
      e "    mov [rcx], rax";
      e "    mov rax, [rdx+64]";
      e "    mov rcx, [rsp+8]";
      e "    mov [rcx], rax";
      e "    xor eax, eax";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sqfield_fail_sa_http_server_req_get_body:";
      e "    mov eax, 2";
      e "    add rsp, 16";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_req_get_header:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov [rsp+24], r8";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_sgh_fail";
      e "    mov rsi, [rdx+40]";
      e "    mov rcx, [rdx+48]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    call .Lh_header_value";
      e "    cmp rax, -1";
      e "    je .Lh_sgh_fail";
      e "    mov [r15], rax";
      e "    mov rax, [rsp+24]";
      e "    mov [rax], r9";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sgh_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_req_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+72], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if (declared "sa_http_server_resp_stream_new" || declared "sa_http_server_resp_new" || declared "sa_http_server_resp_set_content_type" || declared "sa_http_server_resp_stream_write") && not (defined "sa_http_server_resp_stream_new") && not (defined "sa_http_server_resp_new") && not (defined "sa_http_server_resp_set_content_type") && not (defined "sa_http_server_resp_stream_write") then begin
      e "sa_http_server_resp_stream_new:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_srn_fail_sa_http_server_resp_stream_new";
      e "    mov [rsp], rdx";
      e "    mov rax, [rip + sa_hsr_next]";
      e "    inc rax";
      e "    mov [rip + sa_hsr_next], rax";
      e "    mov [rsp+8], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rcx, rax";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov rcx, [rsp]";
      e "    mov rcx, [rcx]";
      e "    mov [rdx], rcx";
      e "    mov [rdx+8], r13";
      e "    mov qword ptr [rdx+16], 0";
      e "    mov qword ptr [rdx+24], 0";
      e "    mov qword ptr [rdx+32], 0";
      e "    mov qword ptr [rdx+40], 0";
      e "    mov qword ptr [rdx+48], 1";
      e "    mov qword ptr [rdx+56], 0";
      e "    mov qword ptr [rdx+64], 0";
      e "    mov qword ptr [rdx+72], 1";
      e "    mov rax, [rsp+8]";
      e "    mov [r14], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_srn_fail_sa_http_server_resp_stream_new:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_resp_new:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sreqs]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+72], 0";
      e "    je .Lh_srn_fail_sa_http_server_resp_new";
      e "    mov [rsp], rdx";
      e "    mov rax, [rip + sa_hsr_next]";
      e "    inc rax";
      e "    mov [rip + sa_hsr_next], rax";
      e "    mov [rsp+8], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov rcx, rax";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov rcx, [rsp]";
      e "    mov rcx, [rcx]";
      e "    mov [rdx], rcx";
      e "    mov [rdx+8], r13";
      e "    mov qword ptr [rdx+16], 0";
      e "    mov qword ptr [rdx+24], 0";
      e "    mov qword ptr [rdx+32], 0";
      e "    mov qword ptr [rdx+40], 0";
      e "    mov qword ptr [rdx+48], 0";
      e "    mov qword ptr [rdx+56], 0";
      e "    mov qword ptr [rdx+64], 0";
      e "    mov qword ptr [rdx+72], 1";
      e "    mov rax, [rsp+8]";
      e "    mov [r14], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_srn_fail_sa_http_server_resp_new:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_resp_set_content_type:";
      e "    mov r9, rdx";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov [rdx+56], rsi";
      e "    mov [rdx+64], r9";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_server_resp_stream_write:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    cmp qword ptr [rdx+40], 0";
      e "    jne .Lh_sw_fail";
      e "    mov [rsp], rdx";
      e "    lea rdi, [rdx+24]";
      e "    lea rcx, [rdx+32]";
      e "    mov rsi, r13";
      e "    mov rdx, r14";
      e "    call .Lh_append_blob";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sw_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_http_server_resp_stream_flush" || declared "sa_http_server_resp_stream_end" || declared "sa_http_server_resp_send" || declared "sa_http_server_resp_stream_free" || declared "sa_http_server_resp_free") && not (defined "sa_http_server_resp_stream_flush") && not (defined "sa_http_server_resp_stream_end") && not (defined "sa_http_server_resp_send") && not (defined "sa_http_server_resp_stream_free") && not (defined "sa_http_server_resp_free") then begin
      e "sa_http_server_resp_stream_flush:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov [rsp], rdx";
      e "    cmp qword ptr [rdx+40], 0";
      e "    jne .Lh_sf_fail";
      e "    cmp qword ptr [rdx+16], 0";
      e "    jne .Lh_sf_body";
      e "    mov rdi, rdx";
      e "    mov rsi, -1";
      e "    call .Lh_resp_headers";
      e "    cmp eax, 0";
      e "    jne .Lh_sf_fail";
      e "    mov rdx, [rsp]";
      e ".Lh_sf_body:";
      e "    cmp qword ptr [rdx+48], 0";
      e "    je .Lh_sf_ok";
      e "    cmp qword ptr [rdx+32], 0";
      e "    je .Lh_sf_ok";
      e "    mov rdi, [rdx]";
      e "    mov rsi, [rdx+24]";
      e "    mov rdx, [rdx+32]";
      e "    call .Lh_send_chunk";
      e "    mov rdx, [rsp]";
      e "    mov qword ptr [rdx+32], 0";
      e ".Lh_sf_ok:";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_sf_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_resp_stream_end:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov [rsp], rdx";
      e "    cmp qword ptr [rdx+40], 0";
      e "    jne .Lh_se_fail";
      e "    cmp qword ptr [rdx+16], 0";
      e "    jne .Lh_se_body";
      e "    cmp qword ptr [rdx+48], 0";
      e "    jne .Lh_se_hdr_chunked";
      e "    mov rsi, [rdx+32]";
      e "    jmp .Lh_se_hdr_go";
      e ".Lh_se_hdr_chunked:";
      e "    mov rsi, -1";
      e ".Lh_se_hdr_go:";
      e "    mov rdi, rdx";
      e "    call .Lh_resp_headers";
      e "    cmp eax, 0";
      e "    jne .Lh_se_fail";
      e "    mov rdx, [rsp]";
      e ".Lh_se_body:";
      e "    cmp qword ptr [rdx+48], 0";
      e "    je .Lh_se_raw";
      e "    cmp qword ptr [rdx+32], 0";
      e "    je .Lh_se_final";
      e "    mov rdi, [rdx]";
      e "    mov rsi, [rdx+24]";
      e "    mov rdx, [rdx+32]";
      e "    call .Lh_send_chunk";
      e "    mov rdx, [rsp]";
      e ".Lh_se_final:";
      e "    mov rdi, [rdx]";
      e "    lea rsi, [rip + sa_h_finalchunk]";
      e "    mov edx, 5";
      e "    call .Lh_send_all";
      e "    jmp .Lh_se_close";
      e ".Lh_se_raw:";
      e "    cmp qword ptr [rdx+32], 0";
      e "    je .Lh_se_close";
      e "    mov rdi, [rdx]";
      e "    mov rsi, [rdx+24]";
      e "    mov rdx, [rdx+32]";
      e "    call .Lh_send_all";
      e ".Lh_se_close:";
      e "    mov rdx, [rsp]";
      e "    mov qword ptr [rdx+40], 1";
      e "    mov rdi, [rdx]";
      e "    mov eax, 3";
      e "    syscall";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_se_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_resp_send:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov [rsp], rdx";
      e "    cmp qword ptr [rdx+40], 0";
      e "    jne .Lh_ss_fail";
      e "    mov rdi, rdx";
      e "    mov rsi, r13";
      e "    call .Lh_resp_headers";
      e "    cmp eax, 0";
      e "    jne .Lh_ss_fail";
      e "    mov rdx, [rsp]";
      e "    cmp r13, 0";
      e "    je .Lh_ss_close";
      e "    mov rdi, [rdx]";
      e "    mov rsi, r12";
      e "    mov rdx, r13";
      e "    call .Lh_send_all";
      e ".Lh_ss_close:";
      e "    mov rdx, [rsp]";
      e "    mov qword ptr [rdx+40], 1";
      e "    mov rdi, [rdx]";
      e "    mov eax, 3";
      e "    syscall";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lh_ss_fail:";
      e "    mov eax, 2";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_http_server_resp_stream_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+72], 0";
      e "    xor eax, eax";
      e "    ret";
      e "sa_http_server_resp_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rdx, [rip + sa_http_sresps]";
      e "    add rdx, rax";
      e "    mov qword ptr [rdx+72], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  (* ---- sa_std multipart (ASM) ---- *)
  if List.exists (fun fs -> Util.starts_with fs.fname "sa_std_multipart") m.sigs then begin
      e ".Lmp_itoa:";
      e "    push rbx";
      e "    push r12";
      e "    mov rbx, rdi";
      e "    sub rsp, 32";
      e "    lea r12, [rsp+32]";
      e "    test rax, rax";
      e "    jnz .Lmp_itoa_loop";
      e "    mov byte ptr [rbx], 48";
      e "    mov eax, 1";
      e "    jmp .Lmp_itoa_out";
      e ".Lmp_itoa_loop:";
      e "    test rax, rax";
      e "    jz .Lmp_itoa_copy";
      e "    xor edx, edx";
      e "    mov ecx, 10";
      e "    div rcx";
      e "    add edx, 48";
      e "    dec r12";
      e "    mov [r12], dl";
      e "    jmp .Lmp_itoa_loop";
      e ".Lmp_itoa_copy:";
      e "    lea r8, [rsp+32]";
      e "    mov rax, r8";
      e "    sub rax, r12";
      e "    mov rcx, rax";
      e "    mov rsi, r12";
      e "    mov rdi, rbx";
      e "    cld";
      e "    rep movsb";
      e ".Lmp_itoa_out:";
      e "    add rsp, 32";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_find_sub:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    mov rbx, rsi";
      e "    mov r12, rcx";
      e "    mov r13, rdx";
      e "    mov r14, r8";
      e "    test r14, r14";
      e "    jz .Lmp_find_empty";
      e "    xor r15, r15";
      e ".Lmp_find_loop:";
      e "    mov rax, r12";
      e "    sub rax, r14";
      e "    cmp r15, rax";
      e "    ja .Lmp_find_none";
      e "    lea r10, [rbx+r15]";
      e "    xor ecx, ecx";
      e ".Lmp_find_cmp:";
      e "    cmp rcx, r14";
      e "    jae .Lmp_find_hit";
      e "    movzx eax, byte ptr [r10+rcx]";
      e "    movzx r9d, byte ptr [r13+rcx]";
      e "    cmp rax, r9";
      e "    jne .Lmp_find_next";
      e "    inc rcx";
      e "    jmp .Lmp_find_cmp";
      e ".Lmp_find_next:";
      e "    inc r15";
      e "    jmp .Lmp_find_loop";
      e ".Lmp_find_hit:";
      e "    mov rax, r15";
      e "    jmp .Lmp_find_out";
      e ".Lmp_find_none:";
      e "    mov rax, -1";
      e "    jmp .Lmp_find_out";
      e ".Lmp_find_empty:";
      e "    xor eax, eax";
      e ".Lmp_find_out:";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_header_value:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rsi";
      e "    mov r12, rcx";
      e "    mov r13, rdx";
      e "    mov r14, r8";
      e "    xor r15, r15";
      e ".Lmp_hv_line:";
      e "    cmp r15, r12";
      e "    jae .Lmp_hv_none";
      e "    mov r8, r15";
      e ".Lmp_hv_findnl:";
      e "    cmp r8, r12";
      e "    jae .Lmp_hv_have_line";
      e "    cmp byte ptr [rbx+r8], 10";
      e "    je .Lmp_hv_have_line";
      e "    inc r8";
      e "    jmp .Lmp_hv_findnl";
      e ".Lmp_hv_have_line:";
      e "    mov [rsp], r8";
      e "    mov r9, r8";
      e "    cmp r9, r15";
      e "    je .Lmp_hv_nextline";
      e "    mov rax, r9";
      e "    dec rax";
      e "    cmp byte ptr [rbx+rax], 13";
      e "    jne .Lmp_hv_scan_colon";
      e "    dec r9";
      e ".Lmp_hv_scan_colon:";
      e "    mov [rsp+16], r9";
      e "    mov r10, r15";
      e ".Lmp_hv_findcolon:";
      e "    cmp r10, r9";
      e "    jae .Lmp_hv_nextline";
      e "    cmp byte ptr [rbx+r10], 58";
      e "    je .Lmp_hv_colon";
      e "    inc r10";
      e "    jmp .Lmp_hv_findcolon";
      e ".Lmp_hv_colon:";
      e "    mov [rsp+8], r10";
      e "    mov r11, r15";
      e "    mov r8, r10";
      e ".Lmp_hv_triml:";
      e "    cmp r11, r8";
      e "    jae .Lmp_hv_trimr";
      e "    movzx eax, byte ptr [rbx+r11]";
      e "    cmp al, 32";
      e "    je .Lmp_hv_triml_inc";
      e "    cmp al, 9";
      e "    je .Lmp_hv_triml_inc";
      e "    jmp .Lmp_hv_trimr";
      e ".Lmp_hv_triml_inc:";
      e "    inc r11";
      e "    jmp .Lmp_hv_triml";
      e ".Lmp_hv_trimr:";
      e "    cmp r8, r11";
      e "    jbe .Lmp_hv_cmp_len";
      e "    mov rax, r8";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lmp_hv_trimr_dec";
      e "    cmp al, 9";
      e "    je .Lmp_hv_trimr_dec";
      e "    jmp .Lmp_hv_cmp_len";
      e ".Lmp_hv_trimr_dec:";
      e "    dec r8";
      e "    jmp .Lmp_hv_trimr";
      e ".Lmp_hv_cmp_len:";
      e "    mov rax, r8";
      e "    sub rax, r11";
      e "    cmp rax, r14";
      e "    jne .Lmp_hv_nextline";
      e "    lea r10, [rbx+r11]";
      e "    xor ecx, ecx";
      e ".Lmp_hv_cmp:";
      e "    cmp rcx, r14";
      e "    jae .Lmp_hv_match";
      e "    movzx eax, byte ptr [r10+rcx]";
      e "    movzx r9d, byte ptr [r13+rcx]";
      e "    cmp eax, 65";
      e "    jb .Lmp_hv_lo1";
      e "    cmp eax, 90";
      e "    ja .Lmp_hv_lo1";
      e "    add eax, 32";
      e ".Lmp_hv_lo1:";
      e "    cmp r9d, 65";
      e "    jb .Lmp_hv_lo2";
      e "    cmp r9d, 90";
      e "    ja .Lmp_hv_lo2";
      e "    add r9d, 32";
      e ".Lmp_hv_lo2:";
      e "    cmp rax, r9";
      e "    jne .Lmp_hv_nextline";
      e "    inc rcx";
      e "    jmp .Lmp_hv_cmp";
      e ".Lmp_hv_match:";
      e "    mov r11, [rsp+8]";
      e "    inc r11";
      e "    mov r8, [rsp+16]";
      e ".Lmp_hv_vtriml:";
      e "    cmp r11, r8";
      e "    jae .Lmp_hv_vtrimr";
      e "    movzx eax, byte ptr [rbx+r11]";
      e "    cmp al, 32";
      e "    je .Lmp_hv_vtriml_inc";
      e "    cmp al, 9";
      e "    je .Lmp_hv_vtriml_inc";
      e "    jmp .Lmp_hv_vtrimr";
      e ".Lmp_hv_vtriml_inc:";
      e "    inc r11";
      e "    jmp .Lmp_hv_vtriml";
      e ".Lmp_hv_vtrimr:";
      e "    cmp r8, r11";
      e "    jbe .Lmp_hv_ret";
      e "    mov rax, r8";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lmp_hv_vtrimr_dec";
      e "    cmp al, 9";
      e "    je .Lmp_hv_vtrimr_dec";
      e "    jmp .Lmp_hv_ret";
      e ".Lmp_hv_vtrimr_dec:";
      e "    dec r8";
      e "    jmp .Lmp_hv_vtrimr";
      e ".Lmp_hv_ret:";
      e "    mov rax, rbx";
      e "    add rax, r11";
      e "    mov r9, r8";
      e "    sub r9, r11";
      e "    jmp .Lmp_hv_out";
      e ".Lmp_hv_nextline:";
      e "    mov r15, [rsp]";
      e "    inc r15";
      e "    jmp .Lmp_hv_line";
      e ".Lmp_hv_none:";
      e "    mov rax, -1";
      e "    xor r9d, r9d";
      e ".Lmp_hv_out:";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_disp_param:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rsi";
      e "    mov r12, rcx";
      e "    mov r13, rdx";
      e "    mov r14, r8";
      e "    mov qword ptr [rsp], 0";
      e ".Lmp_dp_loop:";
      e "    mov rax, [rsp]";
      e "    cmp rax, r12";
      e "    jae .Lmp_dp_none";
      e "    mov [rsp+8], rax";
      e "    lea rsi, [rbx+rax]";
      e "    mov rcx, r12";
      e "    sub rcx, rax";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_dp_none";
      e "    mov rcx, rax";
      e "    mov rax, [rsp+8]";
      e "    add rax, rcx";
      e "    mov [rsp+16], rax";
      e "    test rax, rax";
      e "    jz .Lmp_dp_have";
      e "    mov rcx, rax";
      e "    dec rcx";
      e "    movzx eax, byte ptr [rbx+rcx]";
      e "    cmp al, 59";
      e "    je .Lmp_dp_have";
      e "    cmp al, 32";
      e "    je .Lmp_dp_have";
      e "    cmp al, 9";
      e "    je .Lmp_dp_have";
      e "    jmp .Lmp_dp_retry";
      e ".Lmp_dp_have:";
      e "    mov r15, [rsp+16]";
      e "    add r15, r14";
      e ".Lmp_dp_skip1:";
      e "    cmp r15, r12";
      e "    jae .Lmp_dp_retry";
      e "    movzx eax, byte ptr [rbx+r15]";
      e "    cmp al, 32";
      e "    je .Lmp_dp_skip1_inc";
      e "    cmp al, 9";
      e "    je .Lmp_dp_skip1_inc";
      e "    jmp .Lmp_dp_eqtest";
      e ".Lmp_dp_skip1_inc:";
      e "    inc r15";
      e "    jmp .Lmp_dp_skip1";
      e ".Lmp_dp_eqtest:";
      e "    cmp byte ptr [rbx+r15], 61";
      e "    jne .Lmp_dp_retry";
      e "    inc r15";
      e ".Lmp_dp_skip2:";
      e "    cmp r15, r12";
      e "    jae .Lmp_dp_ret_empty";
      e "    movzx eax, byte ptr [rbx+r15]";
      e "    cmp al, 32";
      e "    je .Lmp_dp_skip2_inc";
      e "    cmp al, 9";
      e "    je .Lmp_dp_skip2_inc";
      e "    jmp .Lmp_dp_valstart";
      e ".Lmp_dp_skip2_inc:";
      e "    inc r15";
      e "    jmp .Lmp_dp_skip2";
      e ".Lmp_dp_ret_empty:";
      e "    mov rax, rbx";
      e "    add rax, r15";
      e "    xor r9d, r9d";
      e "    jmp .Lmp_dp_out";
      e ".Lmp_dp_valstart:";
      e "    cmp byte ptr [rbx+r15], 34";
      e "    jne .Lmp_dp_unquoted";
      e "    mov r8, r15";
      e "    inc r8";
      e ".Lmp_dp_scanq:";
      e "    cmp r8, r12";
      e "    jae .Lmp_dp_none";
      e "    cmp byte ptr [rbx+r8], 34";
      e "    je .Lmp_dp_gotq";
      e "    inc r8";
      e "    jmp .Lmp_dp_scanq";
      e ".Lmp_dp_gotq:";
      e "    mov rax, rbx";
      e "    add rax, r15";
      e "    inc rax";
      e "    mov r9, r8";
      e "    sub r9, r15";
      e "    dec r9";
      e "    jmp .Lmp_dp_out";
      e ".Lmp_dp_unquoted:";
      e "    mov r8, r15";
      e ".Lmp_dp_scanu:";
      e "    cmp r8, r12";
      e "    jae .Lmp_dp_gotu";
      e "    movzx eax, byte ptr [rbx+r8]";
      e "    cmp al, 59";
      e "    je .Lmp_dp_gotu";
      e "    cmp al, 32";
      e "    je .Lmp_dp_gotu";
      e "    cmp al, 9";
      e "    je .Lmp_dp_gotu";
      e "    inc r8";
      e "    jmp .Lmp_dp_scanu";
      e ".Lmp_dp_gotu:";
      e "    mov rax, rbx";
      e "    add rax, r15";
      e "    mov r9, r8";
      e "    sub r9, r15";
      e "    jmp .Lmp_dp_out";
      e ".Lmp_dp_retry:";
      e "    mov rax, [rsp+16]";
      e "    add rax, r14";
      e "    mov [rsp], rax";
      e "    jmp .Lmp_dp_loop";
      e ".Lmp_dp_none:";
      e "    mov rax, -1";
      e "    xor r9d, r9d";
      e ".Lmp_dp_out:";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_write_out:";
      e "    mov [r9], rcx";
      e "    cmp r8, rcx";
      e "    jb .Lmp_wo_trunc";
      e "    test rcx, rcx";
      e "    jz .Lmp_wo_ok";
      e "    mov rdi, rdx";
      e "    cld";
      e "    rep movsb";
      e ".Lmp_wo_ok:";
      e "    xor eax, eax";
      e "    ret";
      e ".Lmp_wo_trunc:";
      e "    mov eax, 9";
      e "    ret";
      e ".Lmp_alloc_raw:";
      e "    mov rcx, [rip + sa_heap_cursor]";
      e "    mov rdx, rcx";
      e "    add rdx, r8";
      e "    add rdx, 8";
      e "    and rdx, -16";
      e "    cmp rdx, 16777216";
      e "    ja .Lmp_alloc_raw_fail";
      e "    mov [rip + sa_heap_cursor], rdx";
      e "    lea rax, [rip + sa_heap]";
      e "    add rax, rcx";
      e "    ret";
      e ".Lmp_alloc_raw_fail:";
      e "    xor eax, eax";
      e "    ret";
      e ".Lmp_alloc_desc:";
      e "    mov rcx, [rip + sa_heap_cursor]";
      e "    mov rdx, rcx";
      e "    add rdx, r8";
      e "    add rdx, 39";
      e "    and rdx, -16";
      e "    cmp rdx, 16777216";
      e "    ja .Lmp_alloc_desc_fail";
      e "    mov [rip + sa_heap_cursor], rdx";
      e "    lea rax, [rip + sa_heap]";
      e "    add rax, rcx";
      e "    mov [rax+8], r8";
      e "    mov [rax+16], r8";
      e "    lea rax, [rax+8]";
      e "    ret";
      e ".Lmp_alloc_desc_fail:";
      e "    xor eax, eax";
      e "    ret";
      e ".Lmp_append:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rcx";
      e "    mov r15, [rbx]";
      e "    test r15, r15";
      e "    jz .Lmp_app_empty";
      e "    mov r14, [r15]";
      e "    jmp .Lmp_app_alloc";
      e ".Lmp_app_empty:";
      e "    xor r14, r14";
      e ".Lmp_app_alloc:";
      e "    mov r8, r14";
      e "    add r8, r13";
      e "    call .Lmp_alloc_desc";
      e "    test rax, rax";
      e "    jz .Lmp_app_out";
      e "    mov [rbx], rax";
      e "    test r14, r14";
      e "    jz .Lmp_app_new";
      e "    lea rsi, [r15+16]";
      e "    lea rdi, [rax+16]";
      e "    mov rcx, r14";
      e "    cld";
      e "    rep movsb";
      e ".Lmp_app_new:";
      e "    lea rdi, [rax+16]";
      e "    mov rcx, r14";
      e "    add rdi, rcx";
      e "    mov rsi, r12";
      e "    mov rcx, r13";
      e "    cld";
      e "    rep movsb";
      e ".Lmp_app_out:";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_append_escape:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rcx";
      e "    xor r14, r14";
      e ".Lmp_ae_loop:";
      e "    cmp r14, r13";
      e "    jae .Lmp_ae_out";
      e "    movzx r15d, byte ptr [r12+r14]";
      e "    cmp r15b, 13";
      e "    je .Lmp_ae_inc";
      e "    cmp r15b, 10";
      e "    je .Lmp_ae_inc";
      e "    cmp r15b, 34";
      e "    je .Lmp_ae_esc";
      e "    cmp r15b, 92";
      e "    je .Lmp_ae_esc";
      e "    jmp .Lmp_ae_one";
      e ".Lmp_ae_esc:";
      e "    mov byte ptr [rip + sa_mp_scratch_byte], 92";
      e "    mov rdi, rbx";
      e "    lea rsi, [rip + sa_mp_scratch_byte]";
      e "    mov ecx, 1";
      e "    call .Lmp_append";
      e ".Lmp_ae_one:";
      e "    mov byte ptr [rip + sa_mp_scratch_byte], r15b";
      e "    mov rdi, rbx";
      e "    lea rsi, [rip + sa_mp_scratch_byte]";
      e "    mov ecx, 1";
      e "    call .Lmp_append";
      e ".Lmp_ae_inc:";
      e "    inc r14";
      e "    jmp .Lmp_ae_loop";
      e ".Lmp_ae_out:";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e "sa_mp_kw_boundary:";
      e "    .byte 98,111,117,110,100,97,114,121,61";
      e "sa_mp_kw_disp:";
      e "    .byte 99,111,110,116,101,110,116,45,100,105,115,112,111,115,105,116";
      e "    .byte 105,111,110";
      e "sa_mp_kw_ct:";
      e "    .byte 99,111,110,116,101,110,116,45,116,121,112,101";
      e "sa_mp_kw_name:";
      e "    .byte 110,97,109,101";
      e "sa_mp_kw_filename:";
      e "    .byte 102,105,108,101,110,97,109,101";
      e "sa_mp_kw_crlfcrlf:";
      e "    .byte 13,10,13,10";
      e "sa_mp_kw_quote:";
      e "    .byte 34";
      e "sa_mp_kw_slash:";
      e "    .byte 47";
      e "sa_mp_kw_semi:";
      e "    .byte 59";
      e "sa_mp_bnd_prefix:";
      e "    .byte 45,45,45,45,115,97,45,115,116,100,45,109,117,108,116,105";
      e "    .byte 112,97,114,116,45";
      e "sa_mp_ct_prefix:";
      e "    .byte 109,117,108,116,105,112,97,114,116,47,102,111,114,109,45,100";
      e "    .byte 97,116,97,59,32,98,111,117,110,100,97,114,121,61";
      e "sa_mp_dd:";
      e "    .byte 45,45";
      e "sa_mp_field_hdr:";
      e "    .byte 13,10,67,111,110,116,101,110,116,45,68,105,115,112,111,115";
      e "    .byte 105,116,105,111,110,58,32,102,111,114,109,45,100,97,116,97";
      e "    .byte 59,32,110,97,109,101,61,34";
      e "sa_mp_field_mid:";
      e "    .byte 34,59,32,102,105,108,101,110,97,109,101,61,34";
      e "sa_mp_file_hdr2:";
      e "    .byte 34,13,10,67,111,110,116,101,110,116,45,84,121,112,101,58";
      e "    .byte 32";
      e "sa_mp_crlf:";
      e "    .byte 13,10";
      e "sa_mp_qcrlfcrlf:";
      e "    .byte 34,13,10,13,10";
      e "sa_mp_enddash:";
      e "    .byte 45,45,13,10";
  end;
  if declared "sa_std_multipart_parse" && not (defined "sa_std_multipart_parse") then begin
      e "sa_std_multipart_parse:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 512";
      e "    mov qword ptr [r8], 0";
      e "    mov [rsp], rdi";
      e "    mov [rsp+8], rsi";
      e "    mov [rsp+16], rdx";
      e "    mov [rsp+24], rcx";
      e "    mov [rsp+32], r8";
      e "    mov rsi, [rsp+16]";
      e "    mov rcx, [rsp+24]";
      e "    lea rdx, [rip + sa_mp_kw_boundary]";
      e "    mov r8, 9";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_bare";
      e "    mov rbx, [rsp+16]";
      e "    add rbx, rax";
      e "    add rbx, 9";
      e "    mov r12, [rsp+24]";
      e "    sub r12, rax";
      e "    sub r12, 9";
      e ".Lmp_parse_triml:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_bnd_done";
      e "    movzx eax, byte ptr [rbx]";
      e "    cmp al, 32";
      e "    je .Lmp_parse_triml_inc";
      e "    cmp al, 9";
      e "    je .Lmp_parse_triml_inc";
      e "    jmp .Lmp_parse_trimr";
      e ".Lmp_parse_triml_inc:";
      e "    inc rbx";
      e "    dec r12";
      e "    jmp .Lmp_parse_triml";
      e ".Lmp_parse_trimr:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_bnd_done";
      e "    mov rax, r12";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lmp_parse_trimr_dec";
      e "    cmp al, 9";
      e "    je .Lmp_parse_trimr_dec";
      e "    jmp .Lmp_parse_bnd_done";
      e ".Lmp_parse_trimr_dec:";
      e "    dec r12";
      e "    jmp .Lmp_parse_trimr";
      e ".Lmp_parse_bnd_done:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_fail1";
      e "    cmp byte ptr [rbx], 34";
      e "    jne .Lmp_parse_bnd_unq";
      e "    lea rsi, [rbx+1]";
      e "    mov rcx, r12";
      e "    dec rcx";
      e "    lea rdx, [rip + sa_mp_kw_quote]";
      e "    mov r8, 1";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    mov r9, rax";
      e "    lea rax, [rbx+1]";
      e "    mov [rsp+40], rax";
      e "    mov [rsp+48], r9";
      e "    jmp .Lmp_parse_have_bnd";
      e ".Lmp_parse_bnd_unq:";
      e "    mov [rsp+40], rbx";
      e "    xor r9, r9";
      e ".Lmp_parse_bnd_scan:";
      e "    cmp r9, r12";
      e "    jae .Lmp_parse_bnd_unq_done";
      e "    movzx eax, byte ptr [rbx+r9]";
      e "    cmp al, 59";
      e "    je .Lmp_parse_bnd_unq_done";
      e "    cmp al, 32";
      e "    je .Lmp_parse_bnd_unq_done";
      e "    cmp al, 9";
      e "    je .Lmp_parse_bnd_unq_done";
      e "    cmp al, 13";
      e "    je .Lmp_parse_bnd_unq_done";
      e "    cmp al, 10";
      e "    je .Lmp_parse_bnd_unq_done";
      e "    inc r9";
      e "    jmp .Lmp_parse_bnd_scan";
      e ".Lmp_parse_bnd_unq_done:";
      e "    mov [rsp+48], r9";
      e "    jmp .Lmp_parse_have_bnd";
      e ".Lmp_parse_bare:";
      e "    mov rsi, [rsp+16]";
      e "    mov rcx, [rsp+24]";
      e "    lea rdx, [rip + sa_mp_kw_slash]";
      e "    mov r8, 1";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    jne .Lmp_parse_fail1";
      e "    mov rsi, [rsp+16]";
      e "    mov rcx, [rsp+24]";
      e "    lea rdx, [rip + sa_mp_kw_semi]";
      e "    mov r8, 1";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    jne .Lmp_parse_fail1";
      e "    mov rbx, [rsp+16]";
      e "    mov r12, [rsp+24]";
      e ".Lmp_parse_btriml:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_bare_done";
      e "    movzx eax, byte ptr [rbx]";
      e "    cmp al, 32";
      e "    je .Lmp_parse_btriml_inc";
      e "    cmp al, 9";
      e "    je .Lmp_parse_btriml_inc";
      e "    cmp al, 13";
      e "    je .Lmp_parse_btriml_inc";
      e "    cmp al, 10";
      e "    je .Lmp_parse_btriml_inc";
      e "    jmp .Lmp_parse_btrimr";
      e ".Lmp_parse_btriml_inc:";
      e "    inc rbx";
      e "    dec r12";
      e "    jmp .Lmp_parse_btriml";
      e ".Lmp_parse_btrimr:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_bare_done";
      e "    mov rax, r12";
      e "    dec rax";
      e "    movzx eax, byte ptr [rbx+rax]";
      e "    cmp al, 32";
      e "    je .Lmp_parse_btrimr_dec";
      e "    cmp al, 9";
      e "    je .Lmp_parse_btrimr_dec";
      e "    cmp al, 13";
      e "    je .Lmp_parse_btrimr_dec";
      e "    cmp al, 10";
      e "    je .Lmp_parse_btrimr_dec";
      e "    jmp .Lmp_parse_bare_done";
      e ".Lmp_parse_btrimr_dec:";
      e "    dec r12";
      e "    jmp .Lmp_parse_btrimr";
      e ".Lmp_parse_bare_done:";
      e "    test r12, r12";
      e "    jz .Lmp_parse_fail1";
      e "    mov [rsp+40], rbx";
      e "    mov [rsp+48], r12";
      e ".Lmp_parse_have_bnd:";
      e "    cmp qword ptr [rsp+48], 0";
      e "    je .Lmp_parse_fail1";
      e "    cmp qword ptr [rsp+48], 200";
      e "    ja .Lmp_parse_fail1";
      e "    mov rax, [rip + sa_mp_parsed_next]";
      e "    inc rax";
      e "    mov [rip + sa_mp_parsed_next], rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov [rsp+56], rax";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov qword ptr [rdx+rax*8], 0";
      e "    mov r8, [rsp+8]";
      e "    call .Lmp_alloc_raw";
      e "    test rax, rax";
      e "    jz .Lmp_parse_fail5";
      e "    mov r13, rax";
      e "    mov rcx, [rsp+56]";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov [rdx+rcx*8], rax";
      e "    lea rdx, [rip + sa_mp_body_len]";
      e "    mov rax, [rsp+8]";
      e "    mov [rdx+rcx*8], rax";
      e "    mov rsi, [rsp]";
      e "    mov rdi, r13";
      e "    mov rcx, [rsp+8]";
      e "    cld";
      e "    rep movsb";
      e "    mov [rsp+448], r13";
      e "    mov byte ptr [rsp+64], 45";
      e "    mov byte ptr [rsp+65], 45";
      e "    mov rsi, [rsp+40]";
      e "    lea rdi, [rsp+64]";
      e "    add rdi, 2";
      e "    mov rcx, [rsp+48]";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, [rsp+48]";
      e "    add rax, 2";
      e "    mov [rsp+320], rax";
      e "    lea rax, [r13]";
      e "    mov rcx, [rsp+8]";
      e "    add rax, rcx";
      e "    mov [rsp+328], rax";
      e "    mov rsi, r13";
      e "    mov rcx, [rsp+8]";
      e "    lea rdx, [rsp+64]";
      e "    mov r8, [rsp+320]";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    add rax, [rsp+320]";
      e "    mov r15, rax";
      e ".Lmp_parse_loop:";
      e "    mov rax, r15";
      e "    add rax, 2";
      e "    cmp rax, [rsp+8]";
      e "    ja .Lmp_parse_fail1";
      e "    mov rbx, [rsp+448]";
      e "    mov rax, rbx";
      e "    add rax, r15";
      e "    cmp word ptr [rax], 0x2D2D";
      e "    je .Lmp_parse_success";
      e "    cmp word ptr [rax], 0x0A0D";
      e "    jne .Lmp_parse_fail1";
      e "    add r15, 2";
      e "    mov [rsp+344], r15";
      e "    mov rbx, [rsp+448]";
      e "    lea rsi, [rbx+r15]";
      e "    mov rcx, [rsp+8]";
      e "    sub rcx, r15";
      e "    lea rdx, [rip + sa_mp_kw_crlfcrlf]";
      e "    mov r8, 4";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    add rax, r15";
      e "    mov [rsp+352], rax";
      e "    mov rax, [rsp+352]";
      e "    sub rax, [rsp+344]";
      e "    mov [rsp+360], rax";
      e "    mov rax, [rsp+352]";
      e "    add rax, 4";
      e "    mov [rsp+368], rax";
      e "    mov rbx, [rsp+448]";
      e "    lea rsi, [rbx+rax]";
      e "    mov rcx, [rsp+8]";
      e "    sub rcx, rax";
      e "    lea rdx, [rsp+64]";
      e "    mov r8, [rsp+320]";
      e "    call .Lmp_find_sub";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    add rax, [rsp+368]";
      e "    mov [rsp+376], rax";
      e "    mov rax, [rsp+376]";
      e "    mov [rsp+384], rax";
      e "    mov rcx, [rsp+368]";
      e "    add rcx, 2";
      e "    cmp rax, rcx";
      e "    jb .Lmp_parse_cend_done";
      e "    mov rbx, [rsp+448]";
      e "    mov rcx, rax";
      e "    sub rcx, 2";
      e "    cmp word ptr [rbx+rcx], 0x0A0D";
      e "    jne .Lmp_parse_cend_done";
      e "    dec qword ptr [rsp+384]";
      e "    dec qword ptr [rsp+384]";
      e ".Lmp_parse_cend_done:";
      e "    mov rbx, [rsp+448]";
      e "    lea rsi, [rbx]";
      e "    mov rax, [rsp+344]";
      e "    add rsi, rax";
      e "    mov rcx, [rsp+360]";
      e "    lea rdx, [rip + sa_mp_kw_disp]";
      e "    mov r8, 19";
      e "    call .Lmp_header_value";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    mov [rsp+392], rax";
      e "    mov [rsp+400], r9";
      e "    mov rsi, [rsp+392]";
      e "    mov rcx, [rsp+400]";
      e "    lea rdx, [rip + sa_mp_kw_name]";
      e "    mov r8, 4";
      e "    call .Lmp_disp_param";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_fail1";
      e "    mov [rsp+408], rax";
      e "    mov [rsp+416], r9";
      e "    mov rsi, [rsp+392]";
      e "    mov rcx, [rsp+400]";
      e "    lea rdx, [rip + sa_mp_kw_filename]";
      e "    mov r8, 8";
      e "    call .Lmp_disp_param";
      e "    mov [rsp+424], rax";
      e "    mov [rsp+432], r9";
      e "    mov rbx, [rsp+448]";
      e "    lea rsi, [rbx]";
      e "    mov rax, [rsp+344]";
      e "    add rsi, rax";
      e "    mov rcx, [rsp+360]";
      e "    lea rdx, [rip + sa_mp_kw_ct]";
      e "    mov r8, 12";
      e "    call .Lmp_header_value";
      e "    mov [rsp+440], rax";
      e "    mov [rsp+448], rbx";
      e "    mov [rsp+456], r9";
      e "    mov rcx, [rsp+56]";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r13, [rdx+rcx*8]";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov r14, [rdx+rcx*8]";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r14";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea rbx, [rip + sa_mp_parts]";
      e "    add rbx, rax";
      e "    mov rax, [rsp+408]";
      e "    sub rax, r13";
      e "    mov [rbx], rax";
      e "    mov rax, [rsp+416]";
      e "    mov [rbx+8], rax";
      e "    mov rax, [rsp+424]";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_store_fn_absent";
      e "    sub rax, r13";
      e "    mov [rbx+16], rax";
      e "    mov rax, [rsp+432]";
      e "    mov [rbx+24], rax";
      e "    jmp .Lmp_parse_store_ct";
      e ".Lmp_parse_store_fn_absent:";
      e "    mov qword ptr [rbx+16], 0";
      e "    mov qword ptr [rbx+24], -1";
      e ".Lmp_parse_store_ct:";
      e "    mov rax, [rsp+440]";
      e "    cmp rax, -1";
      e "    je .Lmp_parse_store_ct_absent";
      e "    sub rax, r13";
      e "    mov [rbx+32], rax";
      e "    mov rax, [rsp+456]";
      e "    mov [rbx+40], rax";
      e "    jmp .Lmp_parse_store_rest";
      e ".Lmp_parse_store_ct_absent:";
      e "    mov qword ptr [rbx+32], 0";
      e "    mov qword ptr [rbx+40], -1";
      e ".Lmp_parse_store_rest:";
      e "    mov rax, [rsp+344]";
      e "    mov [rbx+48], rax";
      e "    mov rax, [rsp+360]";
      e "    mov [rbx+56], rax";
      e "    mov rax, [rsp+368]";
      e "    mov [rbx+64], rax";
      e "    mov rax, [rsp+384]";
      e "    sub rax, [rsp+368]";
      e "    mov [rbx+72], rax";
      e "    mov rcx, [rsp+56]";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    inc qword ptr [rdx+rcx*8]";
      e "    mov r15, [rsp+376]";
      e "    add r15, [rsp+320]";
      e "    jmp .Lmp_parse_loop";
      e ".Lmp_parse_success:";
      e "    mov rax, [rsp+56]";
      e "    inc rax";
      e "    mov rcx, [rsp+32]";
      e "    mov [rcx], rax";
      e "    xor eax, eax";
      e "    jmp .Lmp_parse_cleanup";
      e ".Lmp_parse_fail1:";
      e "    mov eax, 1";
      e "    jmp .Lmp_parse_cleanup";
      e ".Lmp_parse_fail5:";
      e "    mov eax, 5";
      e ".Lmp_parse_cleanup:";
      e "    add rsp, 512";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if (declared "sa_std_multipart_count" || declared "sa_std_multipart_free") &&
     not (defined "sa_std_multipart_count") && not (defined "sa_std_multipart_free") then begin
      e "sa_std_multipart_count:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    ret";
      e "sa_std_multipart_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov qword ptr [rdx+rcx*8], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_std_multipart_part_name" && not (defined "sa_std_multipart_part_name") then begin
      e "sa_std_multipart_part_name:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    cmp r12, rax";
      e "    jae .Lmp_pt_notfound_sa_std_multipart_part_name";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r12";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea r10, [rip + sa_mp_parts]";
      e "    add rax, r10";
      e "    mov [rsp], rax";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r10, [rdx+rcx*8]";
      e "    mov r11, [rsp]";
      e "    mov rax, [r11+0]";
      e "    add rax, r10";
      e "    mov rsi, rax";
      e "    mov rcx, [r11+8]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    mov r9, r15";
      e "    call .Lmp_write_out";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pt_notfound_sa_std_multipart_part_name:";
      e "    mov eax, 3";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_part_filename" && not (defined "sa_std_multipart_part_filename") then begin
      e "sa_std_multipart_part_filename:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    cmp r12, rax";
      e "    jae .Lmp_pt_notfound_sa_std_multipart_part_filename";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r12";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea r10, [rip + sa_mp_parts]";
      e "    add rax, r10";
      e "    mov [rsp], rax";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r10, [rdx+rcx*8]";
      e "    mov r11, [rsp]";
      e "    mov rax, [r11+24]";
      e "    cmp rax, -1";
      e "    je .Lmp_pt_absent_sa_std_multipart_part_filename";
      e "    mov rax, [r11+16]";
      e "    add rax, r10";
      e "    mov rsi, rax";
      e "    mov rcx, [r11+24]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    mov r9, r15";
      e "    call .Lmp_write_out";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pt_absent_sa_std_multipart_part_filename:";
      e "    mov qword ptr [r15], 0";
      e "    mov eax, 100";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pt_notfound_sa_std_multipart_part_filename:";
      e "    mov eax, 3";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_part_content_type" && not (defined "sa_std_multipart_part_content_type") then begin
      e "sa_std_multipart_part_content_type:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    cmp r12, rax";
      e "    jae .Lmp_pt_notfound_sa_std_multipart_part_content_type";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r12";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea r10, [rip + sa_mp_parts]";
      e "    add rax, r10";
      e "    mov [rsp], rax";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r10, [rdx+rcx*8]";
      e "    mov r11, [rsp]";
      e "    mov rax, [r11+40]";
      e "    cmp rax, -1";
      e "    je .Lmp_pt_absent_sa_std_multipart_part_content_type";
      e "    mov rax, [r11+32]";
      e "    add rax, r10";
      e "    mov rsi, rax";
      e "    mov rcx, [r11+40]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    mov r9, r15";
      e "    call .Lmp_write_out";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pt_absent_sa_std_multipart_part_content_type:";
      e "    mov qword ptr [r15], 0";
      e "    mov eax, 100";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pt_notfound_sa_std_multipart_part_content_type:";
      e "    mov eax, 3";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_part_header" && not (defined "sa_std_multipart_part_header") then begin
      e "sa_std_multipart_part_header:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov [rsp], r8";
      e "    mov [rsp+8], r9";
      e "    mov rax, [rsp+80]";
      e "    mov [rsp+24], rax";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    cmp r12, rax";
      e "    jae .Lmp_ph_notfound";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r12";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea r10, [rip + sa_mp_parts]";
      e "    add rax, r10";
      e "    mov [rsp+16], rax";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r10, [rdx+rcx*8]";
      e "    mov r11, [rsp+16]";
      e "    mov rax, [r11+48]";
      e "    add rax, r10";
      e "    mov rsi, rax";
      e "    mov rcx, [r11+56]";
      e "    mov rdx, r13";
      e "    mov r8, r14";
      e "    call .Lmp_header_value";
      e "    cmp rax, -1";
      e "    je .Lmp_ph_notfound";
      e "    mov rsi, rax";
      e "    mov rcx, r9";
      e "    mov rdx, [rsp]";
      e "    mov r8, [rsp+8]";
      e "    mov r9, [rsp+24]";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_ph_notfound:";
      e "    mov eax, 3";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_part_body" && not (defined "sa_std_multipart_part_body") then begin
      e "sa_std_multipart_part_body:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_pcount]";
      e "    mov rax, [rdx+rcx*8]";
      e "    cmp r12, rax";
      e "    jae .Lmp_pb_notfound";
      e "    mov rax, rcx";
      e "    shl rax, 4";
      e "    add rax, r12";
      e "    mov r10, rax";
      e "    shl rax, 4";
      e "    shl r10, 6";
      e "    add rax, r10";
      e "    lea r10, [rip + sa_mp_parts]";
      e "    add rax, r10";
      e "    mov [rsp], rax";
      e "    lea rdx, [rip + sa_mp_body_ptr]";
      e "    mov r10, [rdx+rcx*8]";
      e "    mov r11, [rsp]";
      e "    mov rax, [r11+64]";
      e "    add rax, r10";
      e "    mov [r13], rax";
      e "    mov rax, [r11+72]";
      e "    mov [r14], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_pb_notfound:";
      e "    mov eax, 3";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_new" && not (defined "sa_std_multipart_builder_new") then begin
      e "sa_std_multipart_builder_new:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov rax, [rip + sa_mp_bld_next]";
      e "    mov r14, rax";
      e "    inc rax";
      e "    mov [rip + sa_mp_bld_next], rax";
      e "    mov r12, rax";
      e "    dec rax";
      e "    and eax, 31";
      e "    mov r13, rax";
      e "    mov rsi, r13";
      e "    shl rsi, 6";
      e "    lea r10, [rip + sa_mp_bnd_buf]";
      e "    add rsi, r10";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov [rsp+8], rdx";
      e "    mov rdx, [rsp+8]";
      e "    mov rax, [rdx+r13*8]";
      e "    mov [rsp], rsi";
      e "    mov rsi, rsi";
      e "    lea r10, [rip + sa_mp_bnd_prefix]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, r10";
      e "    mov rcx, 21";
      e "    cld";
      e "    rep movsb";
      e "    mov rax, r14";
      e "    lea rdi, [rsp]";
      e "    mov rsi, [rsp]";
      e "    add rdi, 21";
      e "    call .Lmp_itoa";
      e "    add rax, 21";
      e "    mov rdx, [rsp+8]";
      e "    mov [rdx+r13*8], rax";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    mov qword ptr [rdx+r13*8], 0";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov qword ptr [rdx+r13*8], 0";
      e "    mov [rbx], r12";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_free" && not (defined "sa_std_multipart_builder_free") then begin
      e "sa_std_multipart_builder_free:";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    mov qword ptr [rdx+rcx*8], 0";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov qword ptr [rdx+rcx*8], 0";
      e "    xor eax, eax";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_add_field" && not (defined "sa_std_multipart_builder_add_field") then begin
      e "sa_std_multipart_builder_add_field:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r12, rdi";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov [rsp+24], r8";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov [rsp+16], rcx";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov rax, [rdx+rcx*8]";
      e "    test rax, rax";
      e "    jnz .Lmp_field_fail1";
      e "    lea rax, [rip + sa_mp_bld_body]";
      e "    mov rax, [rsp+16]";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    lea rax, [rdx+rax*8]";
      e "    mov [rsp], rax";
      e "    lea rsi, [rip + sa_mp_dd]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 2";
      e "    call .Lmp_append";
      e "    mov rax, [rsp+16]";
      e "    shl rax, 6";
      e "    lea rsi, [rip + sa_mp_bnd_buf]";
      e "    add rsi, rax";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov rax, [rsp+16]";
      e "    mov rcx, [rdx+rax*8]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, rcx";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_field_hdr]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 40";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, r13";
      e "    mov rcx, r14";
      e "    call .Lmp_append_escape";
      e "    lea rsi, [rip + sa_mp_qcrlfcrlf]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 5";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, r15";
      e "    mov rcx, [rsp+24]";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_crlf]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 2";
      e "    call .Lmp_append";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_field_fail1:";
      e "    mov eax, 1";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_add_file" && not (defined "sa_std_multipart_builder_add_file") then begin
      e "sa_std_multipart_builder_add_file:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov r13, rsi";
      e "    mov r14, rdx";
      e "    mov r15, rcx";
      e "    mov rbx, r9";
      e "    mov [rsp+8], r8";
      e "    mov rcx, rdi";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov [rsp+16], rcx";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov rax, [rdx+rcx*8]";
      e "    test rax, rax";
      e "    jnz .Lmp_file_fail1";
      e "    lea rax, [rip + sa_mp_bld_body]";
      e "    mov rax, [rsp+16]";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    lea rax, [rdx+rax*8]";
      e "    mov [rsp], rax";
      e "    lea rsi, [rip + sa_mp_dd]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 2";
      e "    call .Lmp_append";
      e "    mov rax, [rsp+16]";
      e "    shl rax, 6";
      e "    lea rsi, [rip + sa_mp_bnd_buf]";
      e "    add rsi, rax";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov rax, [rsp+16]";
      e "    mov rcx, [rdx+rax*8]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, rcx";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_field_hdr]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 40";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, r13";
      e "    mov rcx, r14";
      e "    call .Lmp_append_escape";
      e "    lea rsi, [rip + sa_mp_field_mid]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 13";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, r15";
      e "    mov rcx, [rsp+8]";
      e "    call .Lmp_append_escape";
      e "    lea rsi, [rip + sa_mp_file_hdr2]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 17";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rbx";
      e "    mov rcx, [rsp+80]";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_qcrlfcrlf]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 5";
      e "    call .Lmp_append";
      e "    mov rdi, [rsp]";
      e "    mov rsi, [rsp+88]";
      e "    mov rcx, [rsp+96]";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_crlf]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 2";
      e "    call .Lmp_append";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_file_fail1:";
      e "    mov eax, 1";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_boundary" && not (defined "sa_std_multipart_builder_boundary") then begin
      e "sa_std_multipart_builder_boundary:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rsi, [rip + sa_mp_bnd_buf]";
      e "    add rsi, rax";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov rcx, [rdx+rcx*8]";
      e "    mov rdx, r12";
      e "    mov r8, r13";
      e "    mov r9, r14";
      e "    call .Lmp_write_out";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_content_type" && not (defined "sa_std_multipart_builder_content_type") then begin
      e "sa_std_multipart_builder_content_type:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov r13, rdx";
      e "    mov r14, rcx";
      e "    mov r15, r8";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    lea rdi, [rip + sa_mp_scratch2]";
      e "    lea rsi, [rip + sa_mp_ct_prefix]";
      e "    mov rcx, 30";
      e "    cld";
      e "    rep movsb";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov rax, rcx";
      e "    shl rax, 6";
      e "    lea rsi, [rip + sa_mp_bnd_buf]";
      e "    add rsi, rax";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov rcx, [rdx+rcx*8]";
      e "    mov r10, rcx";
      e "    lea rdi, [rip + sa_mp_scratch2]";
      e "    add rdi, 30";
      e "    cld";
      e "    rep movsb";
      e "    lea rsi, [rip + sa_mp_scratch2]";
      e "    mov rcx, r10";
      e "    add rcx, 30";
      e "    mov rdx, r12";
      e "    mov r8, r13";
      e "    mov r9, r14";
      e "    call .Lmp_write_out";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_builder_finish" && not (defined "sa_std_multipart_builder_finish") then begin
      e "sa_std_multipart_builder_finish:";
      e "    push rbx";
      e "    push r12";
      e "    push r13";
      e "    push r14";
      e "    push r15";
      e "    sub rsp, 32";
      e "    mov rbx, rdi";
      e "    mov r12, rsi";
      e "    mov qword ptr [rsi], 0";
      e "    mov rcx, rbx";
      e "    dec rcx";
      e "    and ecx, 31";
      e "    mov [rsp+16], rcx";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov rax, [rdx+rcx*8]";
      e "    test rax, rax";
      e "    jnz .Lmp_fin_fail1";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    mov rax, [rsp+16]";
      e "    lea rax, [rdx+rax*8]";
      e "    mov [rsp], rax";
      e "    lea rsi, [rip + sa_mp_dd]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 2";
      e "    call .Lmp_append";
      e "    mov rax, [rsp+16]";
      e "    shl rax, 6";
      e "    lea rsi, [rip + sa_mp_bnd_buf]";
      e "    add rsi, rax";
      e "    lea rdx, [rip + sa_mp_bnd_len]";
      e "    mov rax, [rsp+16]";
      e "    mov rcx, [rdx+rax*8]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, rcx";
      e "    call .Lmp_append";
      e "    lea rsi, [rip + sa_mp_enddash]";
      e "    mov rdi, [rsp]";
      e "    mov rsi, rsi";
      e "    mov rcx, 4";
      e "    call .Lmp_append";
      e "    lea rdx, [rip + sa_mp_bld_finished]";
      e "    mov rax, [rsp+16]";
      e "    mov qword ptr [rdx+rax*8], 1";
      e "    lea rdx, [rip + sa_mp_bld_body]";
      e "    mov rax, [rsp+16]";
      e "    mov rax, [rdx+rax*8]";
      e "    mov [r12], rax";
      e "    xor eax, eax";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
      e ".Lmp_fin_fail1:";
      e "    mov eax, 1";
      e "    add rsp, 32";
      e "    pop r15";
      e "    pop r14";
      e "    pop r13";
      e "    pop r12";
      e "    pop rbx";
      e "    ret";
  end;
  if declared "sa_std_multipart_buffer_data" && not (defined "sa_std_multipart_buffer_data") then begin e "sa_std_multipart_buffer_data:"; e "    lea rax, [rdi+16]"; e "    ret" end;
  if declared "sa_std_multipart_buffer_len" && not (defined "sa_std_multipart_buffer_len") then begin e "sa_std_multipart_buffer_len:"; e "    mov rax, [rdi]"; e "    ret" end;
  if declared "sa_std_multipart_buffer_free" && not (defined "sa_std_multipart_buffer_free") then begin e "sa_std_multipart_buffer_free:"; e "    xor eax, eax"; e "    ret" end;
  (* ---- sa_std compress (stored-block deflate; gzip/zlib/raw) ---- *)
  if declared "sa_std_compress_supported" && not (defined "sa_std_compress_supported") then begin
    e "sa_std_compress_supported:";
    e "    mov dword ptr [rdi], 1";
    e "    xor eax, eax";
    e "    ret"
  end;
  if (declared "sa_std_compress_encode" || declared "sa_std_compress_decode") &&
     not (defined "sa_std_compress_encode") && not (defined "sa_std_compress_decode") then begin
    e ".Lsa_comp_alloc:";
    e "    mov rcx, [rip + sa_heap_cursor]";
    e "    mov rdx, rcx";
    e "    add rdx, r8";
    e "    add rdx, 39";
    e "    and rdx, -16";
    e "    cmp rdx, 16777216";
    e "    ja .Lsa_comp_alloc_fail";
    e "    mov [rip + sa_heap_cursor], rdx";
    e "    lea rax, [rip + sa_heap]";
    e "    add rax, rcx";
    e "    mov [rax+8], r8";
    e "    mov [rax+16], r8";
    e "    lea rax, [rax+8]";
    e "    ret";
    e ".Lsa_comp_alloc_fail:";
    e "    xor eax, eax";
    e "    ret";
    e ".Lsa_crc32:";
    e "    mov r8d, 0xFFFFFFFF";
    e ".Lsa_crc32_loop:";
    e "    test rcx, rcx";
    e "    jz .Lsa_crc32_done";
    e "    movzx r9d, byte ptr [rsi]";
    e "    inc rsi";
    e "    dec rcx";
    e "    xor r8d, r9d";
    e "    mov r9d, 8";
    e ".Lsa_crc32_bit:";
    e "    mov eax, r8d";
    e "    and eax, 1";
    e "    neg eax";
    e "    and eax, 0xEDB88320";
    e "    shr r8d, 1";
    e "    xor r8d, eax";
    e "    dec r9d";
    e "    jnz .Lsa_crc32_bit";
    e "    jmp .Lsa_crc32_loop";
    e ".Lsa_crc32_done:";
    e "    xor r8d, 0xFFFFFFFF";
    e "    mov eax, r8d";
    e "    ret";
    e ".Lsa_adler32:";
    e "    mov r8d, 1";
    e "    xor r9d, r9d";
    e ".Lsa_adler32_loop:";
    e "    test rcx, rcx";
    e "    jz .Lsa_adler32_done";
    e "    movzx eax, byte ptr [rsi]";
    e "    inc rsi";
    e "    dec rcx";
    e "    add r8d, eax";
    e "    mov eax, r8d";
    e "    xor edx, edx";
    e "    mov r10d, 65521";
    e "    div r10d";
    e "    mov r8d, edx";
    e "    add r9d, r8d";
    e "    mov eax, r9d";
    e "    xor edx, edx";
    e "    div r10d";
    e "    mov r9d, edx";
    e "    jmp .Lsa_adler32_loop";
    e ".Lsa_adler32_done:";
    e "    shl r9d, 16";
    e "    mov eax, r9d";
    e "    or eax, r8d";
    e "    ret"
  end;
  if declared "sa_std_compress_encode" && not (defined "sa_std_compress_encode") then begin
    e "sa_std_compress_encode:";
    e "    push rbx";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    push r15";
    e "    sub rsp, 16";
    e "    mov r12d, edi";
    e "    mov r13, rsi";
    e "    mov r14, rdx";
    e "    mov r15, rcx";
    e "    mov [rsp], rsi";
    e "    mov [rsp+8], rdx";
    e "    cmp r12d, 4";
    e "    je .Lenc_unsup";
    e "    cmp r12d, 1";
    e "    jb .Lenc_inv";
    e "    cmp r12d, 3";
    e "    ja .Lenc_inv";
    e "    mov rax, r14";
    e "    test rax, rax";
    e "    jnz .Lenc_nb";
    e "    mov eax, 1";
    e "    jmp .Lenc_nbdone";
    e ".Lenc_nb:";
    e "    add rax, 65534";
    e "    xor edx, edx";
    e "    mov ecx, 65535";
    e "    div rcx";
    e ".Lenc_nbdone:";
    e "    mov r9, rax";
    e "    shl r9, 2";
    e "    add r9, rax";
    e "    mov r8, r14";
    e "    add r8, r9";
    e "    cmp r12d, 1";
    e "    jne .Lenc_zchk";
    e "    add r8, 18";
    e "    jmp .Lenc_alloc";
    e ".Lenc_zchk:";
    e "    cmp r12d, 2";
    e "    jne .Lenc_alloc";
    e "    add r8, 6";
    e ".Lenc_alloc:";
    e "    call .Lsa_comp_alloc";
    e "    test rax, rax";
    e "    jz .Lenc_nomem";
    e "    mov [r15], rax";
    e "    lea rbx, [rax+16]";
    e "    cmp r12d, 1";
    e "    jne .Lenc_nohead1";
    e "    mov qword ptr [rbx], 0x0000000000088b1f";
    e "    mov word ptr [rbx+8], 0xFF00";
    e "    add rbx, 10";
    e "    jmp .Lenc_blocks";
    e ".Lenc_nohead1:";
    e "    cmp r12d, 2";
    e "    jne .Lenc_blocks";
    e "    mov word ptr [rbx], 0x0178";
    e "    add rbx, 2";
    e ".Lenc_blocks:";
    e ".Lenc_blk:";
    e "    mov rax, r14";
    e "    cmp rax, 65535";
    e "    jbe .Lenc_chunk_ok";
    e "    mov eax, 65535";
    e ".Lenc_chunk_ok:";
    e "    mov r9d, 1";
    e "    cmp r14, rax";
    e "    je .Lenc_final_set";
    e "    xor r9d, r9d";
    e ".Lenc_final_set:";
    e "    mov byte ptr [rbx], r9b";
    e "    mov word ptr [rbx+1], ax";
    e "    mov r9, rax";
    e "    not r9";
    e "    mov word ptr [rbx+3], r9w";
    e "    mov rsi, r13";
    e "    lea rdi, [rbx+5]";
    e "    mov rcx, rax";
    e "    cld";
    e "    rep movsb";
    e "    mov rbx, rdi";
    e "    add r13, rax";
    e "    sub r14, rax";
    e "    test r14, r14";
    e "    jnz .Lenc_blk";
    e "    cmp r12d, 1";
    e "    jne .Lenc_tz";
    e "    mov rsi, [rsp]";
    e "    mov rcx, [rsp+8]";
    e "    call .Lsa_crc32";
    e "    mov [rbx], eax";
    e "    mov r10, [rsp+8]";
    e "    mov [rbx+4], r10d";
    e "    add rbx, 8";
    e "    jmp .Lenc_ok";
    e ".Lenc_tz:";
    e "    cmp r12d, 2";
    e "    jne .Lenc_ok";
    e "    mov rsi, [rsp]";
    e "    mov rcx, [rsp+8]";
    e "    call .Lsa_adler32";
    e "    bswap eax";
    e "    mov [rbx], eax";
    e "    add rbx, 4";
    e ".Lenc_ok:";
    e "    xor eax, eax";
    e "    jmp .Lenc_cleanup";
    e ".Lenc_inv:";
    e "    mov eax, 1";
    e "    jmp .Lenc_cleanup";
    e ".Lenc_nomem:";
    e "    mov eax, 5";
    e "    jmp .Lenc_cleanup";
    e ".Lenc_unsup:";
    e "    mov eax, 8";
    e ".Lenc_cleanup:";
    e "    add rsp, 16";
    e "    pop r15";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    pop rbx";
    e "    ret"
  end;
  if declared "sa_std_compress_decode" && not (defined "sa_std_compress_decode") then begin
    e "sa_std_compress_decode:";
    e "    push rbx";
    e "    push r12";
    e "    push r13";
    e "    push r14";
    e "    push r15";
    e "    sub rsp, 32";
    e "    mov r12d, edi";
    e "    mov r13, rsi";
    e "    mov r14, rdx";
    e "    mov r15, rcx";
    e "    cmp r12d, 4";
    e "    je .Ldec_unsup";
    e "    cmp r12d, 1";
    e "    jb .Ldec_inv";
    e "    cmp r12d, 3";
    e "    ja .Ldec_inv";
    e "    mov rbx, r13";
    e "    cmp r12d, 1";
    e "    jne .Ldec_zchk";
    e "    cmp byte ptr [r13], 31";
    e "    jne .Ldec_inv";
    e "    cmp byte ptr [r13+1], 139";
    e "    jne .Ldec_inv";
    e "    cmp byte ptr [r13+2], 8";
    e "    jne .Ldec_inv";
    e "    add rbx, 10";
    e "    movzx eax, byte ptr [r13+3]";
    e "    mov r8d, eax";
    e "    test al, 4";
    e "    jz .Ldec_gz_name";
    e "    movzx ecx, word ptr [rbx]";
    e "    lea rbx, [rbx+rcx+2]";
    e ".Ldec_gz_name:";
    e "    test r8b, 8";
    e "    jz .Ldec_gz_comment";
    e ".Ldec_gz_skip1:";
    e "    cmp byte ptr [rbx], 0";
    e "    je .Ldec_gz_skip1_done";
    e "    inc rbx";
    e "    jmp .Ldec_gz_skip1";
    e ".Ldec_gz_skip1_done:";
    e "    inc rbx";
    e ".Ldec_gz_comment:";
    e "    test r8b, 16";
    e "    jz .Ldec_gz_done";
    e ".Ldec_gz_skip2:";
    e "    cmp byte ptr [rbx], 0";
    e "    je .Ldec_gz_skip2_done";
    e "    inc rbx";
    e "    jmp .Ldec_gz_skip2";
    e ".Ldec_gz_skip2_done:";
    e "    inc rbx";
    e ".Ldec_gz_done:";
    e "    test r8b, 2";
    e "    jz .Ldec_hdr_done";
    e "    add rbx, 2";
    e "    jmp .Ldec_hdr_done";
    e ".Ldec_zchk:";
    e "    cmp r12d, 2";
    e "    jne .Ldec_hdr_done";
    e "    add rbx, 2";
    e ".Ldec_hdr_done:";
    e "    mov [rsp+24], rbx";
    e "    lea rax, [r13+r14]";
    e "    mov [rsp+16], rax";
    e "    xor r9, r9";
    e ".Ldec_p1:";
    e "    lea rcx, [rbx+5]";
    e "    cmp rcx, [rsp+16]";
    e "    ja .Ldec_inv";
    e "    movzx r8d, byte ptr [rbx]";
    e "    mov eax, r8d";
    e "    shr eax, 1";
    e "    and eax, 3";
    e "    jnz .Ldec_inv";
    e "    movzx eax, word ptr [rbx+1]";
    e "    add r9, rax";
    e "    movzx rcx, word ptr [rbx+1]";
    e "    lea rbx, [rbx+rcx+5]";
    e "    test r8b, 1";
    e "    jz .Ldec_p1";
    e "    mov r8, r9";
    e "    call .Lsa_comp_alloc";
    e "    test rax, rax";
    e "    jz .Ldec_nomem";
    e "    mov [r15], rax";
    e "    lea rbx, [rax+16]";
    e "    mov r12, [rsp+24]";
    e ".Ldec_p2:";
    e "    movzx r9d, byte ptr [r12]";
    e "    movzx ecx, word ptr [r12+1]";
    e "    lea rsi, [r12+5]";
    e "    mov rdi, rbx";
    e "    cld";
    e "    rep movsb";
    e "    mov rbx, rdi";
    e "    mov r12, rsi";
    e "    test r9b, 1";
    e "    jz .Ldec_p2";
    e "    xor eax, eax";
    e "    jmp .Ldec_cleanup";
    e ".Ldec_inv:";
    e "    mov eax, 1";
    e "    jmp .Ldec_cleanup";
    e ".Ldec_nomem:";
    e "    mov eax, 5";
    e "    jmp .Ldec_cleanup";
    e ".Ldec_unsup:";
    e "    mov eax, 8";
    e ".Ldec_cleanup:";
    e "    add rsp, 32";
    e "    pop r15";
    e "    pop r14";
    e "    pop r13";
    e "    pop r12";
    e "    pop rbx";
    e "    ret"
  end;
  if declared "sa_std_compress_buffer_data" && not (defined "sa_std_compress_buffer_data") then begin e "sa_std_compress_buffer_data:"; e "    lea rax, [rdi+16]"; e "    ret" end;
  if declared "sa_std_compress_buffer_len" && not (defined "sa_std_compress_buffer_len") then begin e "sa_std_compress_buffer_len:"; e "    mov rax, [rdi]"; e "    ret" end;
  if declared "sa_std_compress_buffer_free" && not (defined "sa_std_compress_buffer_free") then begin e "sa_std_compress_buffer_free:"; e "    xor eax, eax"; e "    ret" end;
  if declared "sa_fmt_f64" || declared "sa_fmt_f64_into" ||
     declared "sa_fmt_f64_shortest" || declared "sa_fmt_f64_shortest_into" then begin
    e ".Lsa_fmt_f64_core:";
    e "    sub rsp, 64";
    e "    movq xmm0, rdi";
    e "    mov rax, rdi";
    e "    shr rax, 63";
    e "    mov [rsp+0], rax";
    e "    mov [rsp+8], rsi";
    e "    mov rax, 0x7fffffffffffffff";
    e "    movq xmm1, rax";
    e "    andps xmm0, xmm1";
    e "    mov rcx, [rsp+8]";
    e "    mov rax, 0x3fe0000000000000";
    e "    movq xmm1, rax";
    e "    mov rax, 0x4024000000000000";
    e "    movq xmm2, rax";
    e ".Lfmt64_round_loop:";
    e "    test rcx, rcx";
    e "    jz .Lfmt64_round_done";
    e "    divsd xmm1, xmm2";
    e "    dec rcx";
    e "    jmp .Lfmt64_round_loop";
    e ".Lfmt64_round_done:";
    e "    addsd xmm0, xmm1";
    e "    cvttsd2si r8, xmm0";
    e "    mov [rsp+16], r8";
    e "    mov r9d, [rsp+0]";
    e "    mov r12, r10";
    e "    mov esi, 10";
    e "    call .Lsa_fmt_core";
    e "    mov rcx, [rsp+8]";
    e "    test rcx, rcx";
    e "    jz .Lfmt64_done";
    e "    mov byte ptr [r12], 46";
    e "    inc r12";
    e "    mov r8, [rsp+16]";
    e "    cvtsi2sd xmm1, r8";
    e "    subsd xmm0, xmm1";
    e ".Lfmt64_frac_loop:";
    e "    mov rax, 0x4024000000000000";
    e "    movq xmm1, rax";
    e "    mulsd xmm0, xmm1";
    e "    cvttsd2si rax, xmm0";
    e "    mov r8, rax";
    e "    add eax, 48";
    e "    mov [r12], al";
    e "    inc r12";
    e "    cvtsi2sd xmm1, r8";
    e "    subsd xmm0, xmm1";
    e "    dec rcx";
    e "    jnz .Lfmt64_frac_loop";
    e ".Lfmt64_done:";
    e "    mov r11, r12";
    e "    sub r11, r10";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_f64" && not (defined "sa_fmt_f64") then begin
    e "sa_fmt_f64:";
    e "    sub rsp, 128";
    e "    lea r10, [rsp+120]";
    e "    call .Lsa_fmt_f64_core";
    e "    call .Lsa_fmt_finish";
    e "    add rsp, 128";
    e "    ret"
  end;
  if declared "sa_fmt_f64_into" && not (defined "sa_fmt_f64_into") then begin
    e "sa_fmt_f64_into:";
    e "    sub rsp, 128";
    e "    push rdx";
    e "    push rcx";
    e "    push r8";
    e "    lea r10, [rsp+120]";
    e "    call .Lsa_fmt_f64_core";
    e "    pop r8";
    e "    pop rcx";
    e "    pop rdx";
    e "    mov [r8], r11";
    e "    cmp rcx, r11";
    e "    cmovae rcx, r11";
    e "    mov rsi, r10";
    e "    mov rdi, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    add rsp, 128";
    e "    ret"
  end;
  if declared "sa_fmt_f64_shortest" || declared "sa_fmt_f64_shortest_into" then begin
    e ".Lsa_f64_shortest_core:";
    e "    sub rsp, 64";
    e "    mov [rsp], rdi";
    e "    mov [rsp+40], r10";
    e "    mov qword ptr [rsp+8], 0";
    e ".Lsa_short_loop:";
    e "    mov rdi, [rsp]";
    e "    mov rsi, [rsp+8]";
    e "    mov r10, [rsp+40]";
    e "    call .Lsa_fmt_f64_core";
    e "    mov [rsp+16], r11";
    e "    mov [rsp+48], r10";
    e "    mov rsi, [rsp+48]";
    e "    mov rcx, [rsp+16]";
    e "    fldz";
    e "    xor r8, r8";
    e "    mov r9d, 1";
    e "    mov qword ptr [rsp+24], 0";
    e "    mov qword ptr [rsp+32], 0";
    e "    test rcx, rcx";
    e "    jz .Lsa_short_apply";
    e "    movzx eax, byte ptr [rsi]";
    e "    cmp al, 45";
    e "    jne .Lsa_short_parse";
    e "    mov qword ptr [rsp+24], 1";
    e "    inc rsi";
    e "    dec rcx";
    e ".Lsa_short_parse:";
    e "    test rcx, rcx";
    e "    jz .Lsa_short_apply";
    e "    movzx eax, byte ptr [rsi]";
    e "    cmp al, 46";
    e "    je .Lsa_short_dot";
    e "    cmp al, 101";
    e "    je .Lsa_short_exp";
    e "    cmp al, 69";
    e "    je .Lsa_short_exp";
    e "    mov rdx, rax";
    e "    sub rdx, 48";
    e "    sub rsp, 8";
    e "    mov qword ptr [rsp], 10";
    e "    fild qword ptr [rsp]";
    e "    add rsp, 8";
    e "    fmulp";
    e "    sub rsp, 8";
    e "    mov [rsp], rdx";
    e "    fild qword ptr [rsp]";
    e "    add rsp, 8";
    e "    faddp";
    e "    test r9d, r9d";
    e "    jnz .Lsa_short_next";
    e "    inc r8";
    e ".Lsa_short_next:";
    e "    inc rsi";
    e "    dec rcx";
    e "    jmp .Lsa_short_parse";
    e ".Lsa_short_dot:";
    e "    xor r9d, r9d";
    e "    inc rsi";
    e "    dec rcx";
    e "    jmp .Lsa_short_parse";
    e ".Lsa_short_exp:";
    e "    inc rsi";
    e "    dec rcx";
    e "    xor r9d, r9d";
    e "    xor edx, edx";
    e "    test rcx, rcx";
    e "    jz .Lsa_short_exp_apply";
    e "    movzx eax, byte ptr [rsi]";
    e "    cmp al, 45";
    e "    jne .Lsa_short_exp_loop";
    e "    mov r9d, 1";
    e "    inc rsi";
    e "    dec rcx";
    e ".Lsa_short_exp_loop:";
    e "    test rcx, rcx";
    e "    jz .Lsa_short_exp_apply";
    e "    movzx eax, byte ptr [rsi]";
    e "    sub eax, 48";
    e "    imul rdx, rdx, 10";
    e "    add rdx, rax";
    e "    inc rsi";
    e "    dec rcx";
    e "    jmp .Lsa_short_exp_loop";
    e ".Lsa_short_exp_apply:";
    e "    mov rax, rdx";
    e "    test r9d, r9d";
    e "    jz .Lsa_short_exp_pos";
    e "    neg rax";
    e ".Lsa_short_exp_pos:";
    e "    mov [rsp+32], rax";
    e ".Lsa_short_apply:";
    e "    mov rax, [rsp+32]";
    e "    sub rax, r8";
    e "    test rax, rax";
    e "    jz .Lsa_short_sign";
    e "    js .Lsa_short_scale_down";
    e ".Lsa_short_scale_up:";
    e "    test rax, rax";
    e "    jz .Lsa_short_sign";
    e "    sub rsp, 8";
    e "    mov qword ptr [rsp], 10";
    e "    fild qword ptr [rsp]";
    e "    add rsp, 8";
    e "    fmulp";
    e "    dec rax";
    e "    jmp .Lsa_short_scale_up";
    e ".Lsa_short_scale_down:";
    e "    test rax, rax";
    e "    jns .Lsa_short_sign";
    e "    sub rsp, 8";
    e "    mov qword ptr [rsp], 10";
    e "    fild qword ptr [rsp]";
    e "    add rsp, 8";
    e "    fdivp";
    e "    inc rax";
    e "    jmp .Lsa_short_scale_down";
    e ".Lsa_short_sign:";
    e "    cmp qword ptr [rsp+24], 0";
    e "    je .Lsa_short_bits";
    e "    fchs";
    e ".Lsa_short_bits:";
    e "    sub rsp, 8";
    e "    fstp qword ptr [rsp]";
    e "    mov rax, [rsp]";
    e "    add rsp, 8";
    e "    cmp rax, [rsp]";
    e "    je .Lsa_short_found";
    e "    inc qword ptr [rsp+8]";
    e "    cmp qword ptr [rsp+8], 17";
    e "    jbe .Lsa_short_loop";
    e ".Lsa_short_found:";
    e "    mov r11, [rsp+16]";
    e "    mov r10, [rsp+48]";
    e "    xor ecx, ecx";
    e ".Lsa_short_scan:";
    e "    cmp rcx, r11";
    e "    jae .Lsa_short_adddot";
    e "    cmp byte ptr [r10+rcx], 46";
    e "    je .Lsa_short_finish";
    e "    inc rcx";
    e "    jmp .Lsa_short_scan";
    e ".Lsa_short_adddot:";
    e "    mov byte ptr [r10+r11], 46";
    e "    mov byte ptr [r10+r11+1], 48";
    e "    add r11, 2";
    e ".Lsa_short_finish:";
    e "    add rsp, 64";
    e "    ret"
  end;
  if declared "sa_fmt_f64_shortest" && not (defined "sa_fmt_f64_shortest") then begin
    e "sa_fmt_f64_shortest:";
    e "    sub rsp, 176";
    e "    lea r10, [rsp+120]";
    e "    call .Lsa_f64_shortest_core";
    e "    call .Lsa_fmt_finish";
    e "    add rsp, 176";
    e "    ret"
  end;
  if declared "sa_fmt_f64_shortest_into" && not (defined "sa_fmt_f64_shortest_into") then begin
    e "sa_fmt_f64_shortest_into:";
    e "    sub rsp, 176";
    e "    push rsi";
    e "    push rdx";
    e "    push rcx";
    e "    lea r10, [rsp+144]";
    e "    call .Lsa_f64_shortest_core";
    e "    pop rcx";
    e "    pop rdx";
    e "    pop rsi";
    e "    mov [rcx], r11";
    e "    cmp rdx, r11";
    e "    cmovae rdx, r11";
    e "    mov rdi, rsi";
    e "    mov rsi, r10";
    e "    mov rcx, rdx";
    e "    cld";
    e "    rep movsb";
    e "    xor eax, eax";
    e "    add rsp, 176";
    e "    ret"
  end;
  (* loud stubs for every other extern *)
  List.iter
    (fun fsig ->
       if is_extern fsig && not (List.mem fsig.fname builtin_externs) &&
          not (defined fsig.fname)
       then begin
         e (Printf.sprintf "# ocaml-sci stub for extern %s: exits 99 (link a real runtime to replace)" fsig.fname);
         e (Printf.sprintf "%s:" (sanitize fsig.fname));
         e "    mov edi, 99";
         e "    mov eax, 60";
         e "    syscall";
         e "    ud2"
       end)
    m.sigs

let emit_asm m =
  let buf = Buffer.create 16384 in
  let texts : (string, string) Hashtbl.t = Hashtbl.create 8 in
  let e s = Buffer.add_string buf s; Buffer.add_char buf '\n' in
  e "# generated by ocaml-sci (sa build-asm) -- do not edit";
  e "    .intel_syntax noprefix";
  e "    .text";
  emit_builtins m buf;
  List.iter
    (fun fsig ->
       if has_body fsig then begin
         let src = emit_function m fsig texts in
         Buffer.add_string buf src
       end)
    m.sigs;
  (* float constant for uitofp *)
  e "    .section .rodata";
  e "    .p2align 3";
  e "sa_f64_pow63:";
  e (Printf.sprintf "    .quad %Ld" (Int64.bits_of_float 9223372036854775808.0));
  e "sa_f64_absmask:";
  e "    .quad 0x7fffffffffffffff";
  e "sa_f64_ten:";
  e (Printf.sprintf "    .quad %Ld" (Int64.bits_of_float 10.0));
  Hashtbl.iter
    (fun s label ->
       e (Printf.sprintf "%s:" label);
       e (Printf.sprintf "    .ascii \"%s\"" (escape_ascii s));
       e "    .byte 0")
    texts;
  List.iter
    (fun c ->
       e (Printf.sprintf "sa_const_%s:" (sanitize c.cname));
       (match c.ckind with
        | VTable ->
            List.iter
              (fun (_slot, fname) ->
                 let lbl =
                   match find_sig m fname with
                   | Some fs -> fn_label fs
                   | None -> sanitize fname
                 in
                 e (Printf.sprintf "    .quad %s" lbl))
              c.vtable_slots
        | _ ->
       (match c.crepeat_count with
        | Some n ->
            e (Printf.sprintf "    .ascii \"%s\"" (escape_ascii c.cbytes));
            e (Printf.sprintf "    .fill %d, 1, %d" n
                 (match c.crepeat_byte with Some b -> b | None -> 0))
        | None ->
            e (Printf.sprintf "    .ascii \"%s\"" (escape_ascii c.cbytes)))))
    m.consts;
  e "    .section .data";
  e "    .globl sa_argc";
  e "sa_argc: .quad 0";
  e "    .globl sa_argv";
  e "sa_argv: .quad 0";
  e "sa_heap_cursor: .quad 0";
  e "sa_cb_head: .quad 0";
  e "sa_thread_entry: .quad 0";
  e "sa_thread_arg: .quad 0";
  e "sa_thread_tid: .quad 0";
  e "sa_cb_tail: .quad 0";
  e "sa_rand_state: .quad 88172645463325252";
  e "sa_task_next: .quad 0";
  e "sa_chan_next: .quad 0";
  e "sa_sync_next: .quad 0";
  e "sa_mp_parsed_next: .quad 0";
  e "sa_mp_bld_next: .quad 0";
  e "sa_mp_scratch_byte: .quad 0";
  e "sa_hc_next: .quad 0";
  e "sa_hrq_next: .quad 0";
  e "sa_hp_next: .quad 0";
  e "sa_hrd_next: .quad 0";
  e "sa_hs_next: .quad 0";
  e "sa_hq_next: .quad 0";
  e "sa_hsr_next: .quad 0";
  e "sa_f64_2m53:";
  e (Printf.sprintf "    .quad %Ld" (Int64.bits_of_float (1.0 /. 9007199254740992.0)));
  e "    .section .bss";
  e "    .globl sa_heap";
  e "sa_heap: .skip 16777216";
  e "sa_compat_page: .skip 4096";
  e "sa_dlopen_cookie: .skip 8";
  e "sa_dlsym_cookie: .skip 8";
  e "sa_cb_fn: .skip 128";
  e "sa_cb_arg: .skip 128";
  e "sa_chan_head: .skip 512";
  e "sa_chan_tail: .skip 512";
  e "sa_chan_buf: .skip 65536";
  e "sa_mutex_state: .skip 512";
  e "sa_wg_count: .skip 512";
  e "sa_glob_tab: .skip 2048";
  e "sa_mp_pcount: .skip 256";
  e "sa_mp_body_ptr: .skip 256";
  e "sa_mp_body_len: .skip 256";
  e "sa_mp_parts: .skip 40960";
  e "sa_mp_bld_body: .skip 256";
  e "sa_mp_bld_finished: .skip 256";
  e "sa_mp_bnd_buf: .skip 2048";
  e "sa_mp_bnd_len: .skip 256";
  e "sa_mp_scratch2: .skip 512";
  e "sa_hc_used: .skip 256";
  e "sa_http_reqs: .skip 2048";
  e "sa_http_resps: .skip 2048";
  e "sa_http_readers: .skip 1024";
  e "sa_hs_servers: .skip 512";
  e "sa_http_sreqs: .skip 2560";
  e "sa_http_sresps: .skip 2560";
  Buffer.contents buf
