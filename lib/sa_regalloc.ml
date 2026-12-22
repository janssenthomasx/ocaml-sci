(* hark sla-size: SA_REGALLOC=1 -- keep SA temporaries in registers
   instead of frame slots, as a post-emission pass over one function's
   Intel-syntax text.

   The emitter gives every SA register a frame slot ([rbp-N]) and
   routes nearly every instruction through it: compute in rax, store to
   the slot, reload into rcx for the consumer.  This pass works on the
   finished text of one function:

   1. zero-init: [lea rax,[rbp-N]] followed by a run of
      [mov qword ptr [rax+8k], 0] (stack_alloc zeroing) becomes
      [xorps xmm15,xmm15] + [movups [rax+16k], xmm15] (xmm15 is never
      used by the emitter or the runtime templates).
   2. slot forwarding: inside straight-line code a reload
      [mov rY, [rbp-N]] of a slot last stored from rX (rX unchanged
      since) becomes [mov rY, rX] or disappears.
   3. dead slot stores: [mov [rbp-N], rX] whose slot is dead
      (backward liveness over the function CFG) is deleted.
   4. register copy propagation + dead register definitions
      ([mov/lea/movzx/movsx] whose destination is dead).
   5. def retargeting: [op rA, src ; mov rB, rA] with rA dead
      becomes [op rB, src].

   Only "candidate" slots take part: slots never named by a [lea] and
   outside every stack_alloc area (exact extents come from the emitter,
   see [areas]).  No GC root scanner reads frames (manual freelist
   allocator, see Emit_asm.flush_pins), so calls neither read nor write
   candidate slots; their address is never taken.  Every instruction
   the pass does not model kills all forwarding facts and reads every
   register; unknown jump targets read every slot and register.
   Default on (after the r22 equivalence runs); SA_REGALLOC=0 turns
   it off. *)

let enabled () =
  match Sys.getenv_opt "SA_REGALLOC" with
  | Some "0" -> false
  | _ -> true

(* hark sla-size: SA_CS_PRESERVE (default on; =0 off) -- whole-program callee-saved
   contract (see Emit_asm.cs_preserve_all): every call preserves
   rbx/r12-r15.  The post pass then (a) keeps slot->register facts of
   callee-saved families across calls, (b) models push/pop/leave/ret so
   dead writes of callee-saved registers before the epilogue go away,
   (c) promotes candidate slots live across calls into callee-saved
   registers the function does not use, and (d) rewrites the prologue
   push / epilogue pop lists to exactly the callee-saved registers the
   body names (alignment pad push rax / pop rcx iff the count is odd). *)
(* set per function by emit_asm (SA_RET_VOID, default on; =0 off) *)
let ret_void = ref false

let cs_preserve_all =
  match Sys.getenv_opt "SA_CS_PRESERVE" with
  | Some "0" -> false
  | _ -> true

(* SA_XMM15_ZERO=1: whole-program invariant "xmm15 is always zero"
   (_start clears it; no emitted code, runtime entry or template writes
   xmm15 other than the zero-init xorps, which this mode drops).  Only
   for static links: libc may clobber xmm15. *)
let xmm15_zero =
  match Sys.getenv_opt "SA_XMM15_ZERO" with
  | Some "1" -> true
  | _ -> false

(* stack_alloc areas of the function being emitted: (off, size) means
   bytes [rbp-off, rbp-off+size).  Set by Emit_asm.emit_function. *)
let areas : (int * int) list ref = ref []

(* hark sla-size r20m: shared prologue / epilogue stubs requested by
   pushimm_pass; Emit_asm emits one COMDAT stub per key at module end *)
let pro_stubs : (string, string list) Hashtbl.t = Hashtbl.create 8
let epi_stubs : (string, string list) Hashtbl.t = Hashtbl.create 8

(* ---------- registers ---------- *)

let fam_names = [|
  [| "rax"; "eax"; "ax"; "al" |]; [| "rbx"; "ebx"; "bx"; "bl" |];
  [| "rcx"; "ecx"; "cx"; "cl" |]; [| "rdx"; "edx"; "dx"; "dl" |];
  [| "rsi"; "esi"; "si"; "sil" |]; [| "rdi"; "edi"; "di"; "dil" |];
  [| "r8"; "r8d"; "r8w"; "r8b" |]; [| "r9"; "r9d"; "r9w"; "r9b" |];
  [| "r10"; "r10d"; "r10w"; "r10b" |]; [| "r11"; "r11d"; "r11w"; "r11b" |];
  [| "r12"; "r12d"; "r12w"; "r12b" |]; [| "r13"; "r13d"; "r13w"; "r13b" |];
  [| "r14"; "r14d"; "r14w"; "r14b" |]; [| "r15"; "r15d"; "r15w"; "r15b" |];
|]
let f_rbp = 14
let f_rsp = 15
let nfam = 16
let all_regs = (1 lsl nfam) - 1

(* name -> (family, size index 0=64 1=32 2=16 3=8); rbp/rsp families
   are never renamed; ah..dh map to their family with index 4. *)
let reg_tbl : (string, int * int) Hashtbl.t =
  let t = Hashtbl.create 96 in
  Array.iteri (fun f ns -> Array.iteri (fun k n -> Hashtbl.replace t n (f, k)) ns)
    fam_names;
  List.iter (fun n -> Hashtbl.replace t n (f_rbp, 4)) [ "rbp"; "ebp"; "bp"; "bpl" ];
  List.iter (fun n -> Hashtbl.replace t n (f_rsp, 4)) [ "rsp"; "esp"; "sp"; "spl" ];
  List.iter (fun (n, f) -> Hashtbl.replace t n (f, 4))
    [ ("ah", 0); ("bh", 1); ("ch", 2); ("dh", 3) ];
  t

let reg_of s = Hashtbl.find_opt reg_tbl s
let is_full64 s = match reg_of s with Some (f, 0) -> f < 14 | _ -> false
let bit f = 1 lsl f

let is_ident_start c = c >= 'a' && c <= 'z'
let is_ident c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')

(* registers named anywhere in an operand *)
let regs_of (o : string) =
  let m = ref 0 and i = ref 0 and n = String.length o in
  while !i < n do
    if is_ident_start o.[!i] && (!i = 0 || not (is_ident o.[!i - 1])) then begin
      let j = ref !i in
      while !j < n && is_ident o.[!j] do incr j done;
      (match reg_of (String.sub o !i (!j - !i)) with
       | Some (f, _) -> m := !m lor bit f
       | None -> ());
      i := !j
    end else incr i
  done;
  !m

(* rename registers of the families in [sub] (family -> family) *)
let rename_regs (o : string) (sub : int array) =
  let b = Buffer.create (String.length o) in
  let i = ref 0 and n = String.length o and changed = ref false in
  while !i < n do
    if is_ident_start o.[!i] && (!i = 0 || not (is_ident o.[!i - 1])) then begin
      let j = ref !i in
      while !j < n && is_ident o.[!j] do incr j done;
      let w = String.sub o !i (!j - !i) in
      (match reg_of w with
       | Some (f, k) when k < 4 && sub.(f) >= 0 ->
           Buffer.add_string b fam_names.(sub.(f)).(k); changed := true
       | _ -> Buffer.add_string b w);
      i := !j
    end else begin Buffer.add_char b o.[!i]; incr i end
  done;
  if !changed then Some (Buffer.contents b) else None

(* ---------- lines ---------- *)

type ins = { op : string; ops : string array; raw : string option }
type line = Lab of string * string | Ins of ins | Raw of string

let trim = String.trim

let split_ops s =
  let acc = ref [] and cur = Buffer.create 16 and depth = ref 0 in
  String.iter
    (fun c ->
       if c = '[' then incr depth;
       if c = ']' then decr depth;
       if c = ',' && !depth = 0 then begin
         acc := trim (Buffer.contents cur) :: !acc; Buffer.clear cur
       end else Buffer.add_char cur c)
    s;
  let last = trim (Buffer.contents cur) in
  if last <> "" then acc := last :: !acc;
  Array.of_list (List.rev !acc)

let parse_line (l : string) : line =
  let s = trim l in
  let n = String.length s in
  if n = 0 || s.[0] = '#' then Raw l
  else if s.[n - 1] = ':' && not (String.contains s ' ') then Lab (String.sub s 0 (n - 1), l)
  else if s.[0] = '.' then Raw l
  else if String.contains s '"' then Raw l
  else begin
    let s = match String.index_opt s '#' with Some i -> trim (String.sub s 0 i) | None -> s in
    match String.index_opt s ' ' with
    | None -> Ins { op = s; ops = [||]; raw = Some l }
    | Some i ->
        let op = String.sub s 0 i in
        let rest = String.sub s (i + 1) (String.length s - i - 1) in
        Ins { op; ops = split_ops rest; raw = Some l }
  end

let render = function
  | Lab (_, l) -> l
  | Raw l -> l
  | Ins { raw = Some l; _ } -> l
  | Ins { op; ops; raw = None } ->
      if Array.length ops = 0 then "    " ^ op
      else "    " ^ op ^ " " ^ String.concat ", " (Array.to_list ops)

let mk op ops = Ins { op; ops; raw = None }

(* ---------- slots ---------- *)

let find_sub (s : string) (p : string) =
  let n = String.length s and m = String.length p in
  let rec go i = if i + m > n then None else if String.sub s i m = p then Some i else go (i + 1) in
  go 0

(* [rbp-N] inside an operand -> N *)
let slot_in (o : string) =
  match find_sub o "[rbp-" with
  | None -> None
  | Some i ->
      let j = ref (i + 5) and n = String.length o in
      while !j < n && o.[!j] >= '0' && o.[!j] <= '9' do incr j done;
      if !j < n && o.[!j] = ']' && !j > i + 5 then
        Some (int_of_string (String.sub o (i + 5) (!j - i - 5)))
      else None

(* operand is exactly a qword slot reference *)
let slot_exact (o : string) =
  let pre = "qword ptr " in
  let o' =
    if String.length o > String.length pre
       && String.sub o 0 (String.length pre) = pre
    then String.sub o (String.length pre) (String.length o - String.length pre)
    else o
  in
  if String.length o' > 6 && String.sub o' 0 5 = "[rbp-"
     && o'.[String.length o' - 1] = ']'
  then slot_in o' else None

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* ---------- register effects ---------- *)

type kind = K_ok | K_call | K_end | K_jmp of string | K_jcc of string | K_unk | K_lab | K_raw

(* SA_PANIC_STUB: [jmp sa_pk_<status>] enters a shared exit_group stub
   that never returns and reads no register or slot of this function *)
let is_pk_jmp op ops = op = "jmp" && Array.length ops = 1 && starts "sa_pk_" ops.(0)
let arg_regs = bit 0 lor bit 2 lor bit 3 lor bit 4 lor bit 5 lor bit 6 lor bit 7 lor bit f_rsp
let caller_saved = bit 0 lor bit 2 lor bit 3 lor bit 4 lor bit 5 lor bit 6 lor bit 7 lor bit 8 lor bit 9

let cs_fams = bit 1 lor bit 10 lor bit 11 lor bit 12 lor bit 13
let movs = [ "mov"; "movzx"; "movsx"; "movsxd"; "lea" ]
let alu2 = [ "add"; "sub"; "and"; "or"; "xor"; "adc"; "sbb"; "shl"; "shr"; "sar"; "rol"; "ror" ]
let shifts = [ "shl"; "shr"; "sar"; "rol"; "ror" ]
let un1 = [ "neg"; "not"; "inc"; "dec" ]

(* (reads, writes, kind) *)
let reg_rw labels (l : line) =
  match l with
  | Lab _ -> (0, 0, K_lab)
  | Raw _ -> (0, 0, K_raw)
  | Ins { op; ops; _ } ->
      let nops = Array.length ops in
      if op = "xorps" && nops = 2 && ops.(0) = "xmm15" && ops.(1) = "xmm15" then (0, 0, K_ok)
      else if (op = "movups" || op = "movq") && nops = 2 && ops.(1) = "xmm15" && String.contains ops.(0) '[' then
        (regs_of ops.(0), 0, K_ok)
      else if op = "call" then begin
        if cs_preserve_all && nops = 1 && not (starts ".L" ops.(0)) then
          (* SysV call to an SA function or runtime entry: no rax input
             (no varargs); an indirect target operand is read *)
          ((arg_regs land lnot (bit 0)) lor regs_of ops.(0), caller_saved, K_call)
        else (arg_regs, caller_saved, K_call)
      end
      else if cs_preserve_all && op = "rep" && nops = 1
              && (ops.(0) = "movsb" || ops.(0) = "movsq" || ops.(0) = "stosb" || ops.(0) = "stosq") then
        (* string ops write only through rdi: candidate slots never
           have their address taken, so they are untouched *)
        let st = ops.(0) = "stosb" || ops.(0) = "stosq" in
        (bit 5 lor bit 4 lor bit 2 lor (if st then bit 0 else 0),
         bit 5 lor bit 4 lor bit 2, K_ok)
      else if cs_preserve_all && (op = "movq" || op = "movd") && nops = 2
              && not (String.contains ops.(0) '[') && not (String.contains ops.(1) '[') then begin
        match reg_of ops.(0), reg_of ops.(1) with
        | Some (f, (0 | 1)), None when f < 14 -> (0, bit f, K_ok)
        | None, Some (f, (0 | 1)) when f < 14 -> (bit f, 0, K_ok)
        | _ -> (all_regs, 0, K_unk)
      end
      else if cs_preserve_all && op = "leave" && nops = 0 then
        (bit f_rbp, bit f_rbp lor bit f_rsp, K_ok)
      else if cs_preserve_all && (op = "push" || op = "pop") && nops = 1
              && (match reg_of ops.(0) with Some (_, 0) -> true | _ -> false) then begin
        let (f, _) = Option.get (reg_of ops.(0)) in
        if op = "push" then (bit f lor bit f_rsp, bit f_rsp, K_ok)
        else (bit f_rsp, bit f lor bit f_rsp, K_ok)
      end
      else if cs_preserve_all && op = "ret" && nops = 0 then
        (* caller reads rax/rdx(/xmm0); callee-saved registers the
           epilogue did not pop must keep their value.  SA_RET_VOID:
           a Normal SA function returning void (not fallible, not
           main) hands nothing back in rax/rdx *)
        ((if !ret_void then 0 else bit 0 lor bit 3) lor cs_fams lor bit f_rbp lor bit f_rsp, 0, K_end)
      else if op = "syscall" then
        (bit 0 lor bit 5 lor bit 4 lor bit 3 lor bit 8 lor bit 6 lor bit 7,
         bit 0 lor bit 2 lor bit 9, K_call)
      else if op = "ret" || op = "ud2" then (all_regs, 0, K_end)
      else if op = "jmp" && nops = 1 && starts "sa_pk_" ops.(0) then
        (* shared panic stub (SA_PANIC_STUB): exits, reads nothing *)
        (0, 0, K_end)
      else if op.[0] = 'j' then begin
        if nops = 1 && Hashtbl.mem labels ops.(0) then
          (0, 0, if op = "jmp" then K_jmp ops.(0) else K_jcc ops.(0))
        else (all_regs, 0, K_end)
      end
      else if nops = 0 then (all_regs, 0, K_unk)
      else begin
        let d = ops.(0) in
        let r = ref 0 in
        for k = 1 to nops - 1 do r := !r lor regs_of ops.(k) done;
        let dmem = String.contains d '[' in
        if dmem then r := !r lor regs_of d;
        let dreg () = reg_of d in
        if List.mem op movs && nops = 2 then begin
          if dmem then (!r, 0, K_ok)
          else match dreg () with
            | Some (f, k) when k < 4 ->
                let r = if k >= 2 then !r lor bit f else !r in
                (r, bit f, K_ok)
            | _ -> (all_regs, 0, K_unk)
        end
        else if (op = "cmp" || op = "test") && nops = 2 then (!r lor regs_of d, 0, K_ok)
        else if (List.mem op alu2 && nops = 2) || (List.mem op un1 && nops = 1)
                || (op = "imul" && nops = 2) || (starts "cmov" op && nops = 2) then begin
          if dmem then (!r, 0, K_ok)
          else match dreg () with
            | Some (f, k) when k < 4 -> (!r lor bit f, bit f, K_ok)
            | _ -> (all_regs, 0, K_unk)
        end
        else if op = "imul" && nops = 3 && not dmem then
          (match dreg () with
           | Some (f, k) when k < 2 -> (!r, bit f, K_ok)
           | _ -> (all_regs, 0, K_unk))
        else if starts "set" op && nops = 1 then begin
          if dmem then (!r, 0, K_ok)
          else match dreg () with
            | Some (f, k) when k < 4 -> (bit f, bit f, K_ok)
            | _ -> (all_regs, 0, K_unk)
        end
        else (all_regs, 0, K_unk)
      end

let label_index (a : line array) =
  let t = Hashtbl.create 64 in
  Array.iteri (fun i l -> match l with Lab (n, _) -> Hashtbl.replace t n i | _ -> ()) a;
  t

let succs labels kinds i n =
  match kinds.(i) with
  | K_jmp l -> [ Hashtbl.find labels l ]
  | K_end -> []
  | K_jcc l -> [ Hashtbl.find labels l; i + 1 ]
  | _ -> if i + 1 < n then [ i + 1 ] else []

(* backward register liveness; live.(i) = live-in of line i *)
let reg_live (a : line array) labels =
  let n = Array.length a in
  let rw = Array.map (reg_rw labels) a in
  let kinds = Array.map (fun (_, _, k) -> k) rw in
  let live = Array.make n 0 in
  let live_out i =
    if i + 1 >= n && (match kinds.(i) with K_end | K_jmp _ -> false | _ -> true)
    then all_regs
    else List.fold_left (fun acc s -> acc lor live.(s)) 0 (succs labels kinds i n)
  in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = n - 1 downto 0 do
      let (r, w, _) = rw.(i) in
      let li = (live_out i land lnot w) lor r in
      if li <> live.(i) then begin live.(i) <- li; changed := true end
    done
  done;
  (rw, kinds, live_out)

(* ---------- passes ---------- *)

let zero_pass (a : line array) =
  let out = ref [] and i = ref 0 and n = Array.length a in
  let labels = label_index a in
  (* xmm15 is known zero from an earlier xorps in the same block when
     only modelled instructions ran since (no call/unknown/label) *)
  let xz = ref false in
  let track l =
    match l with
    | Lab _ -> xz := false
    | Raw _ -> ()
    | Ins _ ->
        (match reg_rw labels l with
         | (_, _, (K_ok | K_jmp _ | K_jcc _)) -> ()
         | _ -> xz := false)
  in
  let zero_off = function
    | Ins { op = "mov"; ops = [| d; "0" |]; _ } ->
        if d = "qword ptr [rax]" then Some 0
        else if starts "qword ptr [rax+" d && d.[String.length d - 1] = ']' then
          int_of_string_opt (String.sub d 15 (String.length d - 16))
        else None
    | _ -> None
  in
  while !i < n do
    (match a.(!i) with
     | Ins { op = "lea"; ops = [| "rax"; s |]; _ } when slot_exact s <> None ->
         let ks = ref [] and j = ref (!i + 1) in
         let continue_ = ref true in
         while !continue_ && !j < n do
           match zero_off a.(!j) with
           | Some k -> ks := k :: !ks; incr j
           | None -> continue_ := false
         done;
         let ks = List.rev !ks in
         let cnt = List.length ks in
         let contiguous = ks = List.init cnt (fun k -> 8 * k) in
         (* SA_ZERO_ELIDE leaves non-contiguous zero words: pair
            adjacent words into movups, singles into movq (6 bytes
            instead of 8); SA_ZERO_PAIR=0 restores the contiguous-only
            rewrite *)
         let sparse = not contiguous && Sys.getenv_opt "SA_ZERO_PAIR" <> Some "0"
                      && (cnt >= 2 || (cnt = 1 && xmm15_zero))
                      && List.for_all (fun k -> k >= 0) ks
                      && List.sort_uniq compare ks = ks in
         if sparse then begin
           out := a.(!i) :: !out;
           if not xmm15_zero && (not !xz || Sys.getenv_opt "SA_REGALLOC_XZ" = Some "0") then
             out := mk "xorps" [| "xmm15"; "xmm15" |] :: !out;
           xz := true;
           let mem k = if k = 0 then "[rax]" else Printf.sprintf "[rax+%d]" k in
           let rec go = function
             | k :: k2 :: rest when k2 = k + 8 ->
                 out := mk "movups" [| mem k; "xmm15" |] :: !out; go rest
             | k :: rest ->
                 out := mk "movq" [| "qword ptr " ^ mem k; "xmm15" |] :: !out; go rest
             | [] -> () in
           go ks;
           i := !j
         end else
         if cnt >= 2 && contiguous then begin
           out := a.(!i) :: !out;
           if not xmm15_zero && (not !xz || Sys.getenv_opt "SA_REGALLOC_XZ" = Some "0") then
             out := mk "xorps" [| "xmm15"; "xmm15" |] :: !out;
           xz := true;
           let k = ref 0 in
           while !k + 16 <= 8 * cnt do
             out := mk "movups"
                 [| (if !k = 0 then "[rax]" else Printf.sprintf "[rax+%d]" !k); "xmm15" |]
               :: !out;
             k := !k + 16
           done;
           if !k < 8 * cnt then
             out := (if Sys.getenv_opt "SA_ZERO_PAIR" <> Some "0"
                     then mk "movq" [| Printf.sprintf "qword ptr [rax+%d]" !k; "xmm15" |]
                     else mk "mov" [| Printf.sprintf "qword ptr [rax+%d]" !k; "0" |]) :: !out;
           i := !j
         end else begin track a.(!i); out := a.(!i) :: !out; incr i end
     | l -> track l; out := l :: !out; incr i)
  done;
  Array.of_list (List.rev !out)

(* candidate slot test *)
let make_cand (a : line array) =
  let leas = Hashtbl.create 16 in
  Array.iter
    (function
      | Ins { op = "lea"; ops; _ } when Array.length ops = 2 ->
          (match slot_in ops.(1) with Some s -> Hashtbl.replace leas s () | None -> ())
      | _ -> ())
    a;
  let areas = !areas in
  let memo = Hashtbl.create 64 in
  fun s ->
    match Hashtbl.find_opt memo s with
    | Some b -> b
    | None ->
        let b =
          (not (Hashtbl.mem leas s))
          && List.for_all (fun (off, sz) -> not (s <= off && s > off - sz)) areas
          (* a qword at [rbp-s] spans [rbp-s, rbp-s+8): it must not
             reach into an area either *)
          && List.for_all (fun (off, sz) -> not (s - 8 < off && s > off - sz)) areas
        in
        Hashtbl.replace memo s b; b

(* slot forwarding (forward, straight-line) *)
let fwd_pass cand (a : line array) =
  let fmap : (int, int) Hashtbl.t = Hashtbl.create 16 in  (* slot -> family *)
  let kill_reg f =
    let ks = Hashtbl.fold (fun s g acc -> if g = f then s :: acc else acc) fmap [] in
    List.iter (Hashtbl.remove fmap) ks
  in
  let labels = label_index a in
  let out = Array.copy a in
  let drop = Array.make (Array.length a) false in
  Array.iteri
    (fun i l ->
       match l with
       | Lab _ -> Hashtbl.reset fmap
       | Raw _ -> ()
       | Ins { op = "leave"; _ } -> Hashtbl.reset fmap
       | Ins { op; ops; _ } ->
           let handled =
             if op = "mov" && Array.length ops = 2 && is_full64 ops.(0) then
               match slot_exact ops.(1) with
               | Some s when cand s && Hashtbl.mem fmap s ->
                   let src = Hashtbl.find fmap s in
                   let (df, _) = Option.get (reg_of ops.(0)) in
                   if src = df then drop.(i) <- true
                   else out.(i) <- mk "mov" [| ops.(0); fam_names.(src).(0) |];
                   kill_reg df; true
               | _ -> false
             else false
           in
           if not handled then begin
             let (_, w, kind) = reg_rw labels l in
             match kind with
             | K_ok ->
                 (if Array.length ops > 0 then
                    match slot_in ops.(0) with
                    | Some s when op <> "cmp" && op <> "test" -> Hashtbl.remove fmap s
                    | _ -> ());
                 for f = 0 to nfam - 1 do if w land bit f <> 0 then kill_reg f done;
                 if op = "mov" && Array.length ops = 2 && is_full64 ops.(1) then
                   (match slot_exact ops.(0) with
                    | Some s when cand s -> Hashtbl.replace fmap s (fst (Option.get (reg_of ops.(1))))
                    | _ -> ())
             | K_call when cs_preserve_all ->
                 (* callee-saved families survive the call; candidate
                    slots are never written by a callee *)
                 for f = 0 to nfam - 1 do
                   if w land bit f <> 0 || cs_fams land bit f = 0 then kill_reg f
                 done
             | _ -> Hashtbl.reset fmap
           end)
    a;
  let r = ref [] in
  Array.iteri (fun i l -> if not drop.(i) then r := l :: !r) out;
  Array.of_list (List.rev !r)

(* dead slot store elimination; slot sets as sorted int lists would be
   slow on big functions, so candidate slots get dense indices and
   sets are Bytes bitsets (bit nslots = "all") *)
let dse_pass cand (a : line array) =
  let labels = label_index a in
  let idx = Hashtbl.create 64 in
  let nsl = ref 0 in
  let slot_id s =
    match Hashtbl.find_opt idx s with
    | Some i -> i
    | None -> let i = !nsl in Hashtbl.replace idx s i; incr nsl; i
  in
  Array.iter
    (function
      | Ins { ops; _ } ->
          Array.iter (fun o -> match slot_in o with Some s when cand s -> ignore (slot_id s) | _ -> ()) ops
      | _ -> ())
    a;
  let ns = !nsl in
  if ns = 0 then a
  else begin
    let nb = (ns + 8) / 8 in
    let empty () = Bytes.make nb '\000' in
    let set b i = Bytes.set b (i / 8) (Char.chr (Char.code (Bytes.get b (i / 8)) lor (1 lsl (i mod 8)))) in
    let clr b i = Bytes.set b (i / 8) (Char.chr (Char.code (Bytes.get b (i / 8)) land lnot (1 lsl (i mod 8)))) in
    let mem b i = Char.code (Bytes.get b (i / 8)) land (1 lsl (i mod 8)) <> 0 in
    let all () = let b = Bytes.make nb '\255' in b in
    let n = Array.length a in
    let kinds = Array.map (fun l -> let (_, _, k) = reg_rw labels l in k) a in
    (* per line: (reads list, writes list, reads_all) *)
    let rw =
      Array.map
        (fun l ->
           match l with
           | Ins { op; ops; _ } ->
               let r = ref [] and w = ref [] in
               let ra =
                 (op.[0] = 'j' && not (Array.length ops = 1 && Hashtbl.mem labels ops.(0))
                  && not (is_pk_jmp op ops))
               in
               Array.iteri
                 (fun k o ->
                    match slot_in o with
                    | Some s when cand s ->
                        let id = slot_id s in
                        if k = 0 && op = "mov" && Array.length ops = 2
                           && (is_full64 ops.(1) || starts "qword ptr" o) then w := id :: !w
                        else r := id :: !r
                    | _ -> ())
                 ops;
               (!r, List.filter (fun x -> not (List.mem x !r)) !w, ra)
           | _ -> ([], [], false))
        a
    in
    let live = Array.init n (fun _ -> empty ()) in
    let live_out i =
      let o = empty () in
      List.iter
        (fun s -> Bytes.iteri (fun k c -> Bytes.set o k (Char.chr (Char.code c lor Char.code (Bytes.get o k)))) live.(s))
        (succs labels kinds i n);
      o
    in
    let changed = ref true in
    while !changed do
      changed := false;
      for i = n - 1 downto 0 do
        let (r, w, ra) = rw.(i) in
        let li = if ra then all () else begin
            let o = live_out i in
            List.iter (clr o) w; List.iter (set o) r; o
          end in
        if not (Bytes.equal li live.(i)) then begin live.(i) <- li; changed := true end
      done
    done;
    let res = ref [] in
    Array.iteri
      (fun i l ->
         let dead =
           match l with
           | Ins { op = "mov"; ops = [| d; s |]; _ } when is_full64 s ->
               (match slot_exact d with
                | Some sl when cand sl ->
                    let o = live_out i in
                    not (mem o ns) && not (mem o (slot_id sl))
                | _ -> false)
           | _ -> false
         in
         if not dead then res := l :: !res)
      a;
    Array.of_list (List.rev !res)
  end

let reg_pass (a : line array) =
  let labels = label_index a in
  let out = Array.copy a in
  let copies = Array.make nfam (-1) in
  let reset () = Array.fill copies 0 nfam (-1) in
  Array.iteri
    (fun i l ->
       match l with
       | Lab _ -> reset ()
       | Raw _ -> ()
       | Ins { op; ops; _ } ->
           let (_, w, kind) = reg_rw labels l in
           let l' =
             if kind = K_ok && Array.exists (fun c -> c >= 0) copies then begin
               let nops = Array.copy ops and ch = ref false in
               Array.iteri
                 (fun k o ->
                    let skip =
                      (k = 0 && not (String.contains o '[') && op <> "cmp" && op <> "test")
                      || (List.mem op shifts && k = 1)
                    in
                    if not skip then
                      match rename_regs o copies with
                      | Some o' -> nops.(k) <- o'; ch := true
                      | None -> ())
                 ops;
               if !ch then begin
                 let ni = Ins { op; ops = nops; raw = None } in
                 out.(i) <- ni; ni
               end else l
             end else l
           in
           if kind <> K_ok then reset ()
           else begin
             for f = 0 to nfam - 1 do
               if w land bit f <> 0 then begin
                 copies.(f) <- -1;
                 Array.iteri (fun g c -> if c = f then copies.(g) <- -1) copies
               end
             done;
             match l' with
             | Ins { op = "mov"; ops = [| d; s |]; _ } when is_full64 d && is_full64 s && d <> s ->
                 copies.(fst (Option.get (reg_of d))) <- fst (Option.get (reg_of s))
             | _ -> ()
           end)
    a;
  (* dead register definitions *)
  let labels = label_index out in
  let (rw, _, live_out) = reg_live out labels in
  let res = ref [] in
  Array.iteri
    (fun i l ->
       let dead =
         match l with
         | Ins { op; ops = [| d; s |]; _ } when List.mem op movs && not (String.contains d '[') ->
             let (_, w, k) = rw.(i) in
             (k = K_ok && w <> 0 && w land (bit f_rbp lor bit f_rsp) = 0
              && live_out i land w = 0)
             || (op = "mov" && d = s)
         | _ -> false
       in
       if not dead then res := l :: !res)
    out;
  Array.of_list (List.rev !res)

let rec retarget_pass (a : line array) =
  let a = if cs_preserve_all && Sys.getenv_opt "SA_RETARGET_FAR" <> Some "0" then far_retarget a else a in
  let labels = label_index a in
  let (_, _, live_out) = reg_live a labels in
  let n = Array.length a in
  let out = Array.copy a and drop = Array.make n false in
  for i = 0 to n - 2 do
    match out.(i), a.(i + 1) with
    | Ins { op; ops = [| ra; src |]; _ }, Ins { op = "mov"; ops = [| rb; ra' |]; _ }
      when List.mem op movs && not drop.(i) && ra = ra' && is_full64 ra && is_full64 rb && ra <> rb ->
        let (fa, _) = Option.get (reg_of ra) in
        if live_out (i + 1) land bit fa = 0 then begin
          out.(i) <- mk op [| rb; src |]; drop.(i + 1) <- true
        end
    | _ -> ()
  done;
  let r = ref [] in
  Array.iteri (fun i l -> if not drop.(i) then r := l :: !r) out;
  Array.of_list (List.rev !r)

and far_retarget (a : line array) =
  let labels = label_index a in
  let (rw, _, live_out) = reg_live a labels in
  let n = Array.length a in
  let out = Array.copy a and drop = Array.make n false in
  (* SA_CS_PRESERVE mode: non-adjacent form (own liveness; the adjacent
     form runs afterwards on the rewritten text).  [op rA, src ; ... ; mov rB, rA]
     where the lines between are modelled straight-line instructions
     that neither read nor write rB and do not read rA, the def is a
     full or 32-bit write, and rA is dead after the mov: the def writes
     rB directly and the mov goes. *)
  if cs_preserve_all && Sys.getenv_opt "SA_RETARGET_FAR" <> Some "0" then
    for j = 1 to n - 1 do
      match a.(j) with
      | Ins { op = "mov"; ops = [| rb; ra |]; _ } when is_full64 rb && is_full64 ra && rb <> ra && not drop.(j) ->
          let (fa, _) = Option.get (reg_of ra) and (fb, _) = Option.get (reg_of rb) in
          if live_out j land bit fa = 0 then begin
            let k = ref (j - 1) and found = ref (-1) and stop = ref false in
            while not !stop && !k >= 0 && j - !k <= 10 do
              (match out.(!k) with
               | Ins { op; ops = [| d; src |]; _ } when List.mem op movs && not drop.(!k)
                                                     && (match reg_of d with Some (f, (0 | 1)) -> f = fa | _ -> false) ->
                   (* the def: src must not involve rB being written in between (rB untouched) *)
                   ignore src; found := !k; stop := true
               | Ins _ ->
                   let (r, w, kd) = rw.(!k) in
                   if kd <> K_ok || drop.(!k) || r land (bit fa lor bit fb) <> 0 || w land (bit fa lor bit fb) <> 0
                   then stop := true
                   else decr k
               | Raw _ -> decr k
               | Lab _ -> stop := true)
            done;
            if !found >= 0 && !found < j - 1 then
              match out.(!found) with
              | Ins { op; ops = [| d; src |]; _ } ->
                  let (_, z) = Option.get (reg_of d) in
                  out.(!found) <- mk op [| fam_names.(fb).(z); src |];
                  drop.(j) <- true
              | _ -> ()
          end
      | _ -> ()
    done;
  let r = ref [] in
  Array.iteri (fun i l -> if not drop.(i) then r := l :: !r) out;
  Array.of_list (List.rev !r)

(* 6. slot promotion: a candidate slot that is never live across a
   call, a syscall or an unmodelled instruction, and whose every
   access is a modelled instruction, moves into a caller-saved
   register the function never names (rdx, rsi, rdi, r8-r11).
   Slots whose live ranges never meet share a register.  Functions
   with a jump to an unknown target are left alone.  A 32-bit store
   to the slot keeps it in memory (a register write would zero the
   upper half). *)
(* canonical frame: [label:] [push rax] (push cs)* push rbp ; mov rbp, rsp
   ... and every ret preceded by leave (pop cs, reversed)* [pop rcx].
   Returns (index of first prologue push or of push rbp, pushed cs
   families in order, pad, list of ret indices). *)
let cs_order = [ 1; 10; 11; 12; 13 ]
let frame_info (a : line array) =
  let n = Array.length a in
  let is_ins i op o = i < n && (match a.(i) with
      | Ins { op = op'; ops = [| o' |]; _ } -> op' = op && o' = o
      | _ -> false) in
  (* first function label *)
  let rec find_lab i =
    if i >= n then None
    else match a.(i) with
      | Lab (l, _) when not (starts ".L" l) -> Some (i + 1)
      | _ -> find_lab (i + 1)
  in
  match find_lab 0 with
  | None -> None
  | Some p0 ->
      let pad = is_ins p0 "push" "rax" in
      let i = ref (if pad then p0 + 1 else p0) in
      let pushed = ref [] in
      let continue_ = ref true in
      while !continue_ do
        match (if !i < n then a.(!i) else Raw "") with
        | Ins { op = "push"; ops = [| r |]; _ } when
            (match reg_of r with Some (f, 0) -> cs_fams land bit f <> 0 | _ -> false) ->
            pushed := fst (Option.get (reg_of r)) :: !pushed; incr i
        | _ -> continue_ := false
      done;
      let pushed = List.rev !pushed in
      if not (is_ins !i "push" "rbp") then None
      else if not (i := !i + 1; !i < n && (match a.(!i) with
          | Ins { op = "mov"; ops = [| "rbp"; "rsp" |]; _ } -> true | _ -> false)) then None
      else if (List.length pushed mod 2 = 1) <> pad then None
      else begin
        let rets = ref [] and ok = ref true in
        Array.iteri
          (fun r l ->
             match l with
             | Ins { op = "ret"; _ } ->
                 let k = ref (r - 1) in
                 if pad then (if is_ins !k "pop" "rcx" then decr k else ok := false);
                 List.iter
                   (fun f -> if is_ins !k "pop" fam_names.(f).(0) then decr k else ok := false)
                   pushed;
                 if !k >= 0 && (match a.(!k) with Ins { op = "leave"; ops = [||]; _ } -> true | _ -> false)
                 then rets := r :: !rets
                 else ok := false
             | _ -> ())
          a;
        if !ok && !rets <> [] then Some (p0, pushed, pad, !rets) else None
      end

(* cs families named outside the prologue pushes / epilogue pops *)
let cs_body_use (a : line array) (p0, pushed, pad, rets) =
  let skip = Hashtbl.create 16 in
  let np = List.length pushed + (if pad then 1 else 0) in
  for k = p0 to p0 + np - 1 do Hashtbl.replace skip k () done;
  List.iter (fun r -> for k = r - np to r - 1 do Hashtbl.replace skip k () done) rets;
  let m = ref 0 in
  Array.iteri
    (fun i l -> if not (Hashtbl.mem skip i) then match l with
        | Ins { ops; _ } -> Array.iter (fun o -> m := !m lor (regs_of o land cs_fams)) ops
        | _ -> ())
    a;
  !m

(* rewrite pushes/pops to exactly the cs families the body names *)
let frame_pass (a : line array) =
  if not cs_preserve_all || Sys.getenv_opt "SA_CS_FRAME" = Some "0" then a else
  match frame_info a with
  | None -> a
  | Some ((p0, pushed, pad, rets) as fi) ->
      let used = cs_body_use a fi in
      let keep = List.filter (fun f -> used land bit f <> 0) pushed in
      let extra = List.filter (fun f -> used land bit f <> 0 && not (List.mem f pushed)) cs_order in
      let regs = keep @ extra in
      if regs = pushed then a
      else begin
        let npad = List.length regs mod 2 = 1 in
        let np = List.length pushed + (if pad then 1 else 0) in
        let pro = (if npad then [ mk "push" [| "rax" |] ] else [])
                  @ List.map (fun f -> mk "push" [| fam_names.(f).(0) |]) regs in
        let epi = List.map (fun f -> mk "pop" [| fam_names.(f).(0) |]) (List.rev regs)
                  @ (if npad then [ mk "pop" [| "rcx" |] ] else []) in
        let out = ref [] in
        Array.iteri
          (fun i l ->
             if i = p0 then out := List.rev_append pro !out;
             if List.mem (i + np) rets && i + np > i then begin
               (* first line of an epilogue pop run *)
               ()
             end;
             let in_pro = i >= p0 && i < p0 + np in
             let in_epi = List.exists (fun r -> i >= r - np && i < r) rets in
             if List.mem i rets then out := List.rev_append epi !out;
             if not in_pro && not in_epi then out := l :: !out)
          a;
        Array.of_list (List.rev !out)
      end

let promote_ops = [ "mov"; "movzx"; "movsx"; "movsxd"; "cmp"; "test"; "add"; "sub"; "and";
                    "or"; "xor"; "adc"; "sbb"; "imul"; "neg"; "not"; "inc"; "dec";
                    "shl"; "shr"; "sar"; "rol"; "ror" ]
let pool = [ 3; 4; 5; 6; 7; 8; 9 ]  (* rdx rsi rdi r8 r9 r10 r11 *)

let size_prefix o =
  if starts "qword ptr " o then Some 0
  else if starts "dword ptr " o then Some 1
  else if starts "word ptr " o then Some 2
  else if starts "byte ptr " o then Some 3
  else if starts "[" o then None
  else Some (-1)

let promote_pass cand (a : line array) =
  if Sys.getenv_opt "SA_REGALLOC_PROMOTE" = Some "0" then a else
  let labels = label_index a in
  let n = Array.length a in
  let mentioned = ref 0 in
  let unknown_jump = ref false in
  Array.iter
    (function
      | Ins { op; ops; _ } ->
          Array.iter (fun o -> mentioned := !mentioned lor regs_of o) ops;
          if op.[0] = 'j' && not (Array.length ops = 1 && Hashtbl.mem labels ops.(0))
             && not (is_pk_jmp op ops) then
            unknown_jump := true
      | _ -> ())
    a;
  let free = List.filter (fun f -> !mentioned land bit f = 0) pool in
  let free_cs =
    if cs_preserve_all && Sys.getenv_opt "SA_CS_PROMOTE" <> Some "0"
       && frame_info a <> None
    then List.filter (fun f -> !mentioned land bit f = 0) cs_order
    else [] in
  if (free = [] && free_cs = []) || !unknown_jump then a
  else begin
    let kinds = Array.map (fun l -> let (_, _, k) = reg_rw labels l in k) a in
    (* per-slot access check + rewrite plan: slot -> ok *)
    let ok : (int, bool) Hashtbl.t = Hashtbl.create 32 in
    let uses : (int, int) Hashtbl.t = Hashtbl.create 32 in
    let bad s = Hashtbl.replace ok s false in
    Array.iteri
      (fun i l ->
         match l with
         | Ins { op; ops; _ } ->
             Array.iteri
               (fun k o ->
                  match slot_in o with
                  | Some s when cand s ->
                      if not (Hashtbl.mem ok s) then Hashtbl.replace ok s true;
                      Hashtbl.replace uses s (1 + (try Hashtbl.find uses s with Not_found -> 0));
                      let modelled =
                        kinds.(i) = K_ok
                        && (List.mem op promote_ops || starts "cmov" op || starts "set" op)
                        && slot_exact (match size_prefix o with
                            | Some 0 | None -> o
                            | _ -> "qword ptr " ^ String.sub o (String.index o '[') (String.length o - String.index o '[')) <> None
                      in
                      let sz =
                        match size_prefix o with
                        | Some (-1) -> None
                        | Some z -> Some z
                        | None ->
                            let other = ref None in
                            Array.iteri (fun k' o' -> if k' <> k then match reg_of o' with
                                | Some (_, z) when z < 4 -> other := Some z | _ -> ()) ops;
                            !other
                      in
                      let writes = k = 0 && op <> "cmp" && op <> "test" in
                      if not modelled || sz = None || (writes && sz = Some 1) then bad s
                  | _ -> ())
               ops
         | _ -> ())
      a;
    let slots = Hashtbl.fold (fun s b acc -> if b then s :: acc else acc) ok [] in
    if slots = [] then a
    else begin
      (* slot liveness restricted to the chosen slots *)
      let ids = Hashtbl.create 32 in
      List.iteri (fun i s -> Hashtbl.replace ids s i) slots;
      let ns = List.length slots in
      let rd = Array.make n [] and wr = Array.make n [] in
      Array.iteri
        (fun i l ->
           match l with
           | Ins { op; ops; _ } ->
               Array.iteri
                 (fun k o ->
                    match slot_in o with
                    | Some s when Hashtbl.mem ids s ->
                        let id = Hashtbl.find ids s in
                        let full = k = 0 && op = "mov" && Array.length ops = 2
                                   && (is_full64 ops.(1) || starts "qword ptr" o) in
                        if full then wr.(i) <- id :: wr.(i)
                        else begin
                          rd.(i) <- id :: rd.(i);
                          if k = 0 && op <> "cmp" && op <> "test" then wr.(i) <- id :: wr.(i)
                        end
                    | _ -> ())
                 ops
           | _ -> ())
        a;
      let live_in = Array.init n (fun _ -> Bytes.make ns '\000') in
      let live_out i =
        let o = Bytes.make ns '\000' in
        List.iter (fun s -> Bytes.iteri (fun k c -> if c <> '\000' then Bytes.set o k '\001') live_in.(s))
          (succs labels kinds i n);
        o
      in
      let changed = ref true in
      while !changed do
        changed := false;
        for i = n - 1 downto 0 do
          let o = live_out i in
          List.iter (fun id -> if not (List.mem id rd.(i)) then Bytes.set o id '\000') wr.(i);
          List.iter (fun id -> Bytes.set o id '\001') rd.(i);
          if not (Bytes.equal o live_in.(i)) then begin live_in.(i) <- o; changed := true end
        done
      done;
      let outs = Array.init n live_out in
      let excluded = Array.make ns false in
      let excl_unk = Array.make ns false in
      for i = 0 to n - 1 do
        match kinds.(i) with
        | K_call ->
            Bytes.iteri (fun k c -> if c <> '\000' then excluded.(k) <- true) outs.(i)
        | K_unk ->
            Bytes.iteri (fun k c -> if c <> '\000' then (excluded.(k) <- true; excl_unk.(k) <- true)) outs.(i)
        | _ -> ()
      done;
      (* occupancy per line for interference *)
      let order =
        List.sort (fun x y -> compare (Hashtbl.find uses y) (Hashtbl.find uses x)) slots
        |> List.filter (fun s -> not excluded.(Hashtbl.find ids s))
      in
      let assign : (int, int) Hashtbl.t = Hashtbl.create 16 in  (* slot -> fam *)
      let on_reg : (int, int list) Hashtbl.t = Hashtbl.create 8 in  (* fam -> slot ids *)
      let occ i id = Bytes.get live_in.(i) id <> '\000' || Bytes.get outs.(i) id <> '\000' || List.mem id wr.(i) in
      List.iter
        (fun s ->
           let id = Hashtbl.find ids s in
           let fits f =
             let others = try Hashtbl.find on_reg f with Not_found -> [] in
             List.for_all
               (fun t ->
                  let c = ref false in
                  for i = 0 to n - 1 do if not !c && occ i id && occ i t then c := true done;
                  not !c)
               others
           in
           match List.find_opt fits free with
           | Some f ->
               Hashtbl.replace assign s f;
               Hashtbl.replace on_reg f (id :: (try Hashtbl.find on_reg f with Not_found -> []))
           | None -> ())
        order;
      (* callee-saved pool: slots live across calls (never across an
         unmodelled instruction), kept only where the bytes saved on
         the accesses beat the push/pop pair *)
      if free_cs <> [] then begin
        let order_cs =
          List.sort (fun x y -> compare (Hashtbl.find uses y) (Hashtbl.find uses x)) slots
          |> List.filter (fun s -> not excl_unk.(Hashtbl.find ids s) && not (Hashtbl.mem assign s))
        in
        let cs_assign = Hashtbl.create 8 in
        List.iter
          (fun s ->
             let id = Hashtbl.find ids s in
             let fits f =
               let others = try Hashtbl.find on_reg f with Not_found -> [] in
               List.for_all
                 (fun t ->
                    let c = ref false in
                    for i = 0 to n - 1 do if not !c && occ i id && occ i t then c := true done;
                    not !c)
                 others
             in
             match List.find_opt fits free_cs with
             | Some f ->
                 Hashtbl.replace cs_assign s f;
                 Hashtbl.replace on_reg f (id :: (try Hashtbl.find on_reg f with Not_found -> []))
             | None -> ())
          order_cs;
        let gain = Hashtbl.create 8 in
        Hashtbl.iter
          (fun s f ->
             let per = if s <= 128 then 1 else 4 in
             Hashtbl.replace gain f ((try Hashtbl.find gain f with Not_found -> 0) + per * Hashtbl.find uses s))
          cs_assign;
        let min_gain = match Sys.getenv_opt "SA_CS_MIN_GAIN" with
          | Some v -> (try int_of_string v with _ -> 6) | None -> 6 in
        Hashtbl.iter
          (fun s f ->
             let cost = (if f = 1 then 2 else 4) + min_gain in
             if Hashtbl.find gain f > cost then Hashtbl.replace assign s f)
          cs_assign
      end;
      if Hashtbl.length assign = 0 then a
      else
        Array.map
          (fun l ->
             match l with
             | Ins { op; ops; _ } ->
                 let ch = ref false in
                 let nops =
                   Array.mapi
                     (fun k o ->
                        match slot_in o with
                        | Some s when Hashtbl.mem assign s ->
                            let f = Hashtbl.find assign s in
                            let z =
                              match size_prefix o with
                              | Some z when z >= 0 -> z
                              | _ ->
                                  let other = ref 0 in
                                  Array.iteri (fun k' o' -> if k' <> k then match reg_of o' with
                                      | Some (_, z) when z < 4 -> other := z | _ -> ()) ops;
                                  !other
                            in
                            ch := true; fam_names.(f).(z)
                        | _ -> o)
                     ops
                 in
                 if !ch then Ins { op; ops = nops; raw = None } else l
             | _ -> l)
          a
    end
  end

(* final peepholes (SA_CS_PRESERVE mode): cmp r,0 -> test r,r;
   jmp to the next label; mov r,0 -> xor r32,r32 and add/sub r,0 deleted
   where the flags are dead; a repeated identical and r,imm. *)
let flag_readers = [ "adc"; "sbb"; "pushf"; "pushfq"; "lahf"; "syscall"; "rcl"; "rcr" ]
let flag_writers = [ "cmp"; "test"; "add"; "sub"; "and"; "or"; "xor"; "neg"; "imul" ]
let flags_dead labels (a : line array) i =
  let n = Array.length a in
  let rec go j steps =
    if steps > 40 || j >= n then false
    else match a.(j) with
      | Lab _ | Raw _ -> go (j + 1) steps
      | Ins { op; ops; _ } ->
          if op = "jmp" then
            (if Array.length ops = 1 && Hashtbl.mem labels ops.(0)
             then go (Hashtbl.find labels ops.(0)) (steps + 1) else false)
          else if op.[0] = 'j' || starts "set" op || starts "cmov" op || List.mem op flag_readers then false
          else if op = "call" || op = "ret" || op = "ud2" then true
          else if List.mem op flag_writers then true
          else if List.mem op [ "mov"; "movzx"; "movsx"; "movsxd"; "lea"; "push"; "pop"; "leave";
                                "xorps"; "movups"; "movq"; "movd"; "not"; "nop" ] then go (j + 1) (steps + 1)
          else false
  in
  go (i + 1) 0

(* unreachable code: after an unconditional jmp/ret/ud2, instructions
   up to the next label that something references are dead (a label is
   referenced when any instruction operand or directive names it; non-.L
   labels always are).  Directives are kept. *)
let dead_pass (a : line array) =
  if Sys.getenv_opt "SA_DEAD" = Some "0" then a else
  let refd = Hashtbl.create 64 in
  let scan_ids str =
    let n = String.length str in
    let i = ref 0 in
    while !i < n - 1 do
      if str.[!i] = '.' && str.[!i + 1] = 'L' && (!i = 0 || not (is_ident str.[!i - 1] || str.[!i - 1] = '_')) then begin
        let j = ref (!i + 2) in
        while !j < n && (is_ident str.[!j] || str.[!j] = '_' || (str.[!j] >= 'A' && str.[!j] <= 'Z') || str.[!j] = '.' || str.[!j] = '$') do incr j done;
        Hashtbl.replace refd (String.sub str !i (!j - !i)) ();
        i := !j
      end else incr i
    done
  in
  Array.iter
    (function
      | Ins { ops; _ } -> Array.iter scan_ids ops
      | Raw l -> scan_ids l
      | Lab _ -> ())
    a;
  let live = ref true in
  let out = ref [] in
  Array.iter
    (fun l ->
       match l with
       | Lab (name, _) ->
           if (not (starts ".L" name)) || Hashtbl.mem refd name then begin
             live := true; out := l :: !out
           end else if !live then out := l :: !out
       | Raw _ -> out := l :: !out
       | Ins { op; _ } ->
           if !live then begin
             out := l :: !out;
             if op = "jmp" || op = "ret" || op = "ud2" then live := false
           end)
    a;
  Array.of_list (List.rev !out)

(* rsp-relative frame operands: in a canonical frame whose body never
   moves rsp (no push/pop/rsp arithmetic outside the prologue and the
   epilogues), [rbp-N] equals [rsp+(F-N)] for F = the prologue's
   sub rsp, F.  An operand with N > 128 (disp32 from rbp) and F-N <= 127
   (disp8 from rsp) is two bytes shorter rsp-relative. *)
(* hark sla-size r20m SA_REMAT (default on with SA_CS_PRESERVE; =0 off):
   a slot whose only write is [mov [rbp-s], R] right after
   [lea R, [rbp-A]] holds the frame-constant rbp-A wherever it is
   read (rbp never changes in the body), so the store goes and every
   [mov X, [rbp-s]] becomes [lea X, [rbp-A]] -- only when the
   estimated encoding (rsp-relative disp8 after rsp_pass) is not
   larger.  Any other reference to the slot (other width, other
   instruction, overlapping offset, a second write) keeps it. *)
let remat_pass cand (a : line array) =
  if Sys.getenv_opt "SA_REMAT" = Some "0" then a else
  let n = Array.length a in
  let fsz =
    let r = ref None in
    (try for i = 0 to min (n - 1) 12 do
         match a.(i) with
         | Ins { op = "sub"; ops = [| "rsp"; f |]; _ } -> r := int_of_string_opt f; raise Exit
         | _ -> () done with Exit -> ());
    !r in
  let enc off =
    if off <= 128 then 4
    else match fsz with Some f when f - off >= 0 && f - off <= 127 -> 5 | _ -> 7 in
  let lea_exact o =
    if starts "[rbp-" o && o.[String.length o - 1] = ']' then slot_in o else None in
  (* per slot: lea stores (i, A), kill stores, rewritable loads,
     other reads, bad *)
  let refs : (int, ((int * int) list ref * int list ref * int list ref * int list ref * bool ref)) Hashtbl.t =
    Hashtbl.create 64 in
  let get s = match Hashtbl.find_opt refs s with
    | Some r -> r
    | None -> let r = (ref [], ref [], ref [], ref [], ref false) in Hashtbl.replace refs s r; r in
  let all_offs = Hashtbl.create 64 in
  (* kind per line for its slot: 1 lea store, 2 kill store *)
  let skind = Array.make n 0 and sslot = Array.make n (-1) and sval = Array.make n (-1) in
  Array.iteri
    (fun i l -> match l with
       | Ins { op; ops; _ } ->
           Array.iteri
             (fun k o ->
                match slot_in o with
                | None -> ()
                | Some s ->
                    Hashtbl.replace all_offs s ();
                    let (st, kl, ld, rd, bad) = get s in
                    let nops = Array.length ops in
                    if op = "mov" && nops = 2 && k = 0 && slot_exact o = Some s
                       && (is_full64 ops.(1)
                           || (starts "qword ptr" o && int_of_string_opt ops.(1) <> None)) then begin
                      let lea_src =
                        if i > 0 && is_full64 ops.(1) then
                          match a.(i - 1) with
                          | Ins { op = "lea"; ops = [| r; src |]; _ } when r = ops.(1) ->
                              (match lea_exact src with Some ar when ar <> s -> Some ar | _ -> None)
                          | _ -> None
                        else None in
                      sslot.(i) <- s;
                      (match lea_src with
                       | Some ar -> st := (i, ar) :: !st; skind.(i) <- 1; sval.(i) <- ar
                       | None -> kl := i :: !kl; skind.(i) <- 2)
                    end
                    else if op = "mov" && nops = 2 && k = 1 && slot_exact o = Some s
                            && is_full64 ops.(0) then
                      ld := i :: !ld
                    else if k = nops - 1 && nops = 2 && (op = "cmp" || op = "test")
                            || (op = "mov" && nops = 2 && k = 1)
                            || (op = "push" && nops = 1) then
                      rd := i :: !rd
                    else if op = "cmp" && nops = 2 && k = 0 then rd := i :: !rd
                    else bad := true)
             ops
       | _ -> ())
    a;
  let slots =
    Hashtbl.fold
      (fun s (st, _, ld, _, bad) acc ->
         if !st <> [] && !ld <> [] && not !bad && cand s && List.length !st <= 60
            && not (Hashtbl.fold (fun s' () acc -> acc || (s' <> s && s' > s - 8 && s' < s + 8)) all_offs false)
         then s :: acc else acc)
      refs [] in
  if slots = [] || n * List.length slots > 4_000_000 then a else
  let labels = label_index a in
  let kinds = Array.map (fun l -> let (_, _, k) = reg_rw labels l in k) a in
  let ok_cfg =
    Array.for_all
      (fun k -> match k with
         | K_jmp l | K_jcc l -> Hashtbl.mem labels l
         | _ -> true) kinds
    && Array.for_all
         (fun l -> match l with
            | Ins { op; ops; _ } ->
                not (op.[0] = 'j' && Array.length ops = 1
                     && not (Hashtbl.mem labels ops.(0)) && not (is_pk_jmp op ops))
            | _ -> true) a in
  if not ok_cfg then a else
  let del = Hashtbl.create 16 and rew = Hashtbl.create 64 in
  let inv = Array.make n (-1) and inm = Array.make n 0 in
  let meet x y = if x = -1 then y else if y = -1 then x else if x = y then x else -2 in
  List.iter
    (fun s ->
       let (st, _, ld, rd, _) = Hashtbl.find refs s in
       let ids = Hashtbl.create 8 in
       List.iteri (fun k (si, _) -> Hashtbl.replace ids si k) !st;
       Array.fill inv 0 n (-1); Array.fill inm 0 n 0;
       let changed = ref true in
       while !changed do
         changed := false;
         for i = 0 to n - 1 do
           let (ov, om) =
             if sslot.(i) = s then
               (if skind.(i) = 1 then (sval.(i), 1 lsl Hashtbl.find ids i) else (-2, 0))
             else (inv.(i), inm.(i)) in
           List.iter
             (fun j ->
                let v = meet inv.(j) ov and m = inm.(j) lor om in
                if v <> inv.(j) || m <> inm.(j) then
                  (inv.(j) <- v; inm.(j) <- m; changed := true))
             (succs labels kinds i n)
         done
       done;
       let good = List.filter (fun li -> inv.(li) >= 0) !ld in
       let needed =
         List.fold_left (fun acc li -> if inv.(li) >= 0 then acc else acc lor inm.(li)) 0 !ld in
       let needed = List.fold_left (fun acc ri -> acc lor inm.(ri)) needed !rd in
       let dels = List.filter (fun (si, _) -> needed land (1 lsl Hashtbl.find ids si) = 0) !st in
       let delta =
         List.fold_left (fun acc li -> acc + enc inv.(li) - enc s) 0 good
         - List.length dels * enc s in
       if delta < 0 then begin
         List.iter (fun (si, _) -> Hashtbl.replace del si ()) dels;
         List.iter (fun li -> Hashtbl.replace rew li inv.(li)) good
       end)
    slots;
  if Hashtbl.length rew = 0 && Hashtbl.length del = 0 then a else begin
    let out = ref [] in
    Array.iteri
      (fun i l ->
         if Hashtbl.mem del i then ()
         else match Hashtbl.find_opt rew i, l with
           | Some ar, Ins { ops; _ } ->
               out := mk "lea" [| ops.(0); Printf.sprintf "[rbp-%d]" ar |] :: !out
           | _ -> out := l :: !out)
      a;
    Array.of_list (List.rev !out)
  end

(* hark sla-size r20m SA_NOFRAME (default on with SA_CS_PRESERVE; =0 off):
   a body that, after every other pass, names neither rbp nor rsp
   outside its standard frame needs no frame pointer and no frame:
   [mov rbp, rsp] and [sub rsp, F] go and each [leave] becomes
   [pop rbp].  [push rbp] stays, so the stack alignment at every
   call is unchanged. *)
let noframe_pass (a : line array) =
  if Sys.getenv_opt "SA_NOFRAME" = Some "0" then a else
  let n = Array.length a in
  let mov_i = ref (-1) and sub_i = ref (-1) and ok = ref true and seen_push = ref false in
  Array.iteri
    (fun i l -> match l with
       | Ins { op = "push"; ops = [| "rbp" |]; _ } ->
           if !seen_push then ok := false else seen_push := true
       | Ins { op = "mov"; ops = [| "rbp"; "rsp" |]; _ } ->
           if !mov_i >= 0 then ok := false else mov_i := i
       | Ins { op = "sub"; ops = [| "rsp"; f |]; _ }
         when !mov_i >= 0 && !sub_i < 0 && i = !mov_i + 1 && int_of_string_opt f <> None ->
           sub_i := i
       | Ins { op = "leave"; ops = [||]; _ } -> ()
       | Ins { op = ("push" | "pop"); ops = [| r |]; _ } when r <> "rbp" && r <> "rsp"
                                                         && not (String.contains r '[') -> ()
       | Ins { op = "pop"; ops = [| "rbp" |]; _ } -> ok := false
       | Ins { op; ops; _ } ->
           if op = "enter" || op = "pushf" || op = "popf" || op = "pushfq" || op = "popfq"
           || op = "push" || op = "pop"
           || Array.exists (fun o -> regs_of o land (bit f_rbp lor bit f_rsp) <> 0) ops
           then ok := false
       | Raw r ->
           let t = trim r in
           if t <> "" && t.[0] <> '.' && t.[0] <> '#' then ok := false
       | Lab _ -> ())
    a;
  if not !ok || !mov_i < 0 || not !seen_push || n = 0 then a
  else begin
    let out = ref [] in
    Array.iteri
      (fun i l ->
         if i = !mov_i || i = !sub_i then ()
         else match l with
           | Ins { op = "leave"; ops = [||]; _ } -> out := mk "pop" [| "rbp" |] :: !out
           | _ -> out := l :: !out)
      a;
    Array.of_list (List.rev !out)
  end

let rsp_pass (a : line array) =
  if Sys.getenv_opt "SA_RSP_FRAME" = Some "0" then a else
  match frame_info a with
  | None -> a
  | Some (p0, pushed, pad, rets) ->
      let np = List.length pushed + (if pad then 1 else 0) in
      (* p0+np = push rbp, +1 mov rbp,rsp, +2 sub rsp,F *)
      let fsz =
        match a.(p0 + np + 2) with
        | Ins { op = "sub"; ops = [| "rsp"; f |]; _ } -> int_of_string_opt f
        | _ -> None
      in
      match fsz with
      | None -> a
      | Some f ->
          let skip = Hashtbl.create 16 in
          for k = p0 to p0 + np + 2 do Hashtbl.replace skip k () done;
          List.iter (fun r -> for k = r - np - 1 to r do Hashtbl.replace skip k () done) rets;
          let moves = ref false in
          Array.iteri
            (fun i l -> if not (Hashtbl.mem skip i) then match l with
                | Ins { op; ops; _ } ->
                    if op = "push" || op = "pop" || op = "leave" || op = "enter" || op = "pushf" || op = "popf"
                       || op = "pushfq" || op = "popfq"
                       || (Array.length ops > 0 && regs_of ops.(0) land bit f_rsp <> 0
                           && not (String.contains ops.(0) '['))
                    then moves := true
                | _ -> ())
            a;
          if !moves then a
          else
            Array.mapi
              (fun i l ->
                 if Hashtbl.mem skip i then l else
                 match l with
                 | Ins { op; ops; _ } ->
                     let ch = ref false in
                     let nops =
                       Array.map
                         (fun o ->
                            match slot_in o with
                            | Some n when n > 128 && f - n >= 0 && f - n <= 127 ->
                                let k = Option.get (find_sub o "[rbp-") in
                                let j = String.index_from o k ']' in
                                ch := true;
                                String.sub o 0 k
                                ^ (if f - n = 0 then "[rsp]" else Printf.sprintf "[rsp+%d]" (f - n))
                                ^ String.sub o (j + 1) (String.length o - j - 1)
                            | _ -> o)
                         ops
                     in
                     if !ch then Ins { op; ops = nops; raw = None } else l
                 | _ -> l)
              a

(* hark sla-size r20m SA_FRAME_SORT (default on with SA_CS_PRESERVE; =0
   off): frame re-layout.  Every frame reference is an exact [rbp-N]
   (optimize bails otherwise), so the frame is a set of objects: the
   stack areas (from emit_asm) plus the byte ranges the remaining
   [rbp-N] accesses touch, merged where they overlap.  Objects are
   re-placed by references per byte: the hottest within rbp-128 (disp8
   from rbp), the next within 127 bytes above rsp (disp8 after
   rsp_pass), cold ones in between.  Each object keeps its offset
   modulo 16, its size and its contents; F is unchanged.  Bails on a
   frame address it cannot bound (lea outside an area, unknown access
   width, rsp-based operands before rsp_pass, rep string ops, raw text
   naming rbp/rsp). *)
let frame_sort_pass (a : line array) =
  if Sys.getenv_opt "SA_FRAME_SORT" = Some "0" then a else
  match frame_info a with
  | None -> a
  | Some (p0, pushed, pad, rets) ->
  let np = List.length pushed + (if pad then 1 else 0) in
  let fsz =
    if p0 + np + 2 < Array.length a then
      match a.(p0 + np + 2) with
      | Ins { op = "sub"; ops = [| "rsp"; f |]; _ } -> int_of_string_opt f
      | _ -> None
    else None in
  match fsz with
  | None -> a
  | Some f ->
  let exception Bail in
  try
    let skip = Hashtbl.create 16 in
    for k = p0 to p0 + np + 2 do Hashtbl.replace skip k () done;
    List.iter (fun r -> for k = r - np - 1 to r do Hashtbl.replace skip k () done) rets;
    let width op ops k =
      let o = ops.(k) in
      let pre p = starts p o in
      if pre "byte ptr" then 1 else if pre "word ptr" then 2
      else if pre "dword ptr" then 4 else if pre "qword ptr" then 8
      else if pre "xmmword ptr" then 16
      else if op = "lea" then 0
      else if op = "movups" || op = "movaps" || op = "movdqu" || op = "movdqa" then 16
      else if op = "movq" || op = "movsd" then 8
      else if op = "movd" || op = "movss" then 4
      else begin
        let w = ref (-1) in
        Array.iteri
          (fun j o' ->
             if j <> k && !w < 0 then
               match reg_of (trim o') with
               | Some (fm, sz) when fm < 14 ->
                   w := (match sz with 0 -> 8 | 1 -> 4 | 2 -> 2 | _ -> 1)
               | Some _ -> raise Bail
               | None -> ())
          ops;
        if !w < 0 then raise Bail else !w
      end
    in
    (* accesses: (line, operand, N, width) *)
    let acc = ref [] in
    Array.iteri
      (fun i l ->
         match l with
         | Raw r ->
             if find_sub r "rbp" <> None || find_sub r "rsp" <> None then raise Bail
         | Ins { op; ops; _ } when not (Hashtbl.mem skip i) ->
             if starts "rep" op || starts "stos" op || starts "movs" op && Array.length ops = 0
             then begin
               (* [lea X,[rbp-N] .. mov ecx,K .. rep stos/movs{b,d,q}]:
                  every frame address in the window must have its K
                  units inside one stack area *)
               let unit_ = match ops with
                 | [| x |] when String.length x >= 5 ->
                     (match x.[String.length x - 1] with
                      | 'q' -> 8 | 'd' -> 4 | 'w' -> 2 | 'b' -> 1 | _ -> raise Bail)
                 | _ -> raise Bail in
               let k = ref None and leas = ref [] in
               for j = max 0 (i - 8) to i - 1 do
                 match a.(j) with
                 | Ins { op = "mov"; ops = [| ("ecx" | "rcx"); c |]; _ } -> k := int_of_string_opt c
                 | Ins { op = "lea"; ops = [| _; o |]; _ } ->
                     (match slot_in o with Some nn -> leas := nn :: !leas | None -> ())
                 | Lab _ -> k := None; leas := []
                 | _ -> ()
               done;
               match !k with
               | None -> raise Bail
               | Some kk ->
                   List.iter
                     (fun nn ->
                        if not (List.exists
                                  (fun (off, sz) -> nn <= off && nn - kk * unit_ >= off - sz)
                                  !areas) then raise Bail)
                     !leas
             end;
             Array.iteri
               (fun k o ->
                  if find_sub o "[rsp" <> None then raise Bail;
                  match slot_in o with
                  | Some nn -> acc := (i, k, nn, width op ops k) :: !acc
                  | None -> ())
               ops
         | _ -> ())
      a;
    if !acc = [] then raise Bail;
    (* intervals in N space: [lo, hi) = addresses rbp-hi .. rbp-lo *)
    let ivs = ref (List.map (fun (off, sz) -> (off - sz, off, true)) !areas) in
    List.iter
      (fun (_, _, nn, w) ->
         if nn > f || nn <= 0 then raise Bail;
         if w = 0 then begin
           (* a frame address escapes: it must lie inside an area *)
           if not (List.exists (fun (off, sz) -> nn <= off && nn > off - sz) !areas) then raise Bail
         end else begin
           if nn - w < 0 then raise Bail;
           ivs := (nn - w, nn, false) :: !ivs
         end)
      !acc;
    List.iter (fun (lo, hi, _) -> if lo < 0 || hi > f then raise Bail) !ivs;
    let sorted = List.sort compare !ivs in
    let objs = ref [] in
    List.iter
      (fun (lo, hi, ar) ->
         match !objs with
         | (plo, phi, par) :: rest when lo < phi -> objs := (plo, max hi phi, par || ar) :: rest
         | _ -> objs := (lo, hi, ar) :: !objs)
      sorted;
    let objs = Array.of_list (List.rev !objs) in
    let no = Array.length objs in
    let find nn w =
      let lo = if w = 0 then nn - 1 else nn - w in
      let r = ref (-1) in
      Array.iteri (fun k (olo, ohi, _) -> if lo >= olo && nn <= ohi then r := k) objs;
      if !r < 0 then raise Bail else !r in
    let accs = List.map (fun (i, k, nn, w) -> (i, k, nn, find nn w)) !acc in
    let cnt = Array.make no 0 in
    List.iter (fun (_, _, _, o) -> cnt.(o) <- cnt.(o) + 1) accs;
    let cheap nn = nn <= 128 || f - nn <= 127 in
    let before = List.length (List.filter (fun (_, _, nn, _) -> cheap nn) accs) in
    let size k = let (lo, hi, _) = objs.(k) in hi - lo in
    let algn k = let (_, _, ar) = objs.(k) in if ar then 16 else 8 in
    let ord = List.sort
        (fun x y ->
           let dx = float cnt.(x) /. float (max 8 (size x))
           and dy = float cnt.(y) /. float (max 8 (size y)) in
           if dx <> dy then compare dy dx else compare x y)
        (List.init no (fun k -> k)) in
    let modp x m = ((x mod m) + m) mod m in
    let place_up cur k =
      let (_, hi, _) = objs.(k) in
      let m = algn k in
      let h = ref (cur + size k) in
      while modp !h m <> modp hi m do incr h done;
      !h in
    let place_down cur k =
      let (_, hi, _) = objs.(k) in
      let m = algn k in
      let h = ref cur in
      while modp !h m <> modp hi m do decr h done;
      !h in
    let layout fv =
      let newhi = Array.make no (-1) in
      let top = ref 0 and bot = ref fv and botused = ref 0 in
      let mid = ref [] in
      List.iter
        (fun k ->
           if !top < 128 then begin
             let h = place_up !top k in newhi.(k) <- h; top := h
           end else if !botused + size k <= 128 then begin
             let h = place_down !bot k in
             newhi.(k) <- h; bot := h - size k; botused := fv - !bot
           end else mid := k :: !mid)
        ord;
      List.iter
        (fun k -> let h = place_up !top k in newhi.(k) <- h; top := h)
        (List.rev !mid);
      if !top > !bot || Array.exists (fun h -> h > fv) newhi then None else Some newhi in
    (* SA_FRAME_SHRINK (default on; =0 keeps F): smallest F' = F mod 16
       that holds the re-placed objects *)
    let total = Array.fold_left (fun acc (lo, hi, _) -> acc + (hi - lo)) 0 objs in
    let fv0 =
      if Sys.getenv_opt "SA_FRAME_SHRINK" = Some "0" then f
      else begin
        let x = ref (max 16 total) in
        while modp !x 16 <> modp f 16 do incr x done;
        min !x f
      end in
    let rec try_fv fv =
      if fv >= f then (match layout f with Some nh -> (f, nh) | None -> raise Bail)
      else match layout fv with Some nh -> (fv, nh) | None -> try_fv (fv + 16) in
    let (fv, newhi) = try_fv fv0 in
    let cheap_v nn = nn <= 128 || fv - nn <= 127 in
    let nn' (nn, o) = let (_, hi, _) = objs.(o) in nn - hi + newhi.(o) in
    let after = List.length (List.filter (fun (_, _, nn, o) -> cheap_v (nn' (nn, o))) accs) in
    if after < before || (after = before && fv = f) then raise Bail;
    let b = Array.copy a in
    let rw = Hashtbl.create 64 in
    List.iter (fun (i, k, nn, o) -> Hashtbl.replace rw (i, k) (nn, nn' (nn, o))) accs;
    Array.iteri
      (fun i l ->
         match l with
         | Ins { op; ops; _ } ->
             let ch = ref false in
             let nops = Array.mapi
                 (fun k o -> match Hashtbl.find_opt rw (i, k) with
                    | Some (nn, n2) when nn <> n2 ->
                        let p = Option.get (find_sub o "[rbp-") in
                        let j = String.index_from o p ']' in
                        ch := true;
                        String.sub o 0 p ^ Printf.sprintf "[rbp-%d]" n2
                        ^ String.sub o (j + 1) (String.length o - j - 1)
                    | _ -> o) ops in
             if !ch then b.(i) <- Ins { op; ops = nops; raw = None }
         | _ -> ())
      a;
    if fv <> f then b.(p0 + np + 2) <- mk "sub" [| "rsp"; string_of_int fv |];
    b
  with Bail -> a

let peep_pass (a : line array) =
  if Sys.getenv_opt "SA_PEEP" = Some "0" then a else
  let labels = label_index a in
  let n = Array.length a in
  let out = Array.copy a and drop = Array.make n false in
  let low32 r = match reg_of r with Some (f, (0 | 1)) when f < 14 -> Some fam_names.(f).(1) | _ -> None in
  for i = 0 to n - 1 do
    match a.(i) with
    | Ins { op = "cmp"; ops = [| r; "0" |]; _ } when (match reg_of r with Some (f, (0 | 1)) -> f < 14 | _ -> false) ->
        out.(i) <- mk "test" [| r; r |]
    | Ins { op = "jmp"; ops = [| l |]; _ } when Hashtbl.mem labels l ->
        let j = ref (i + 1) and hit = ref false in
        while !j < n && (match a.(!j) with Lab _ | Raw _ -> true | _ -> false) do
          (match a.(!j) with Lab (l', _) when l' = l -> hit := true | _ -> ());
          incr j
        done;
        if !hit then drop.(i) <- true
    | Ins { op = "mov"; ops = [| r; "0" |]; _ } when low32 r <> None && flags_dead labels a i ->
        let r32 = Option.get (low32 r) in
        out.(i) <- mk "xor" [| r32; r32 |]
    | Ins { op = "mov"; ops = [| r; k |]; _ }
      when Sys.getenv_opt "SA_IMM32_ZX" <> Some "0" && is_full64 r && low32 r <> None
           && String.length k > 0 && k.[0] >= '1' && k.[0] <= '9'
           && String.for_all (fun c -> c >= '0' && c <= '9') k
           && (match Int64.of_string_opt k with
               | Some v -> Int64.compare v 0L > 0 && Int64.compare v 0xFFFFFFFFL <= 0
               | None -> false) ->
        (* hark sla-size r20m SA_IMM32_ZX: a 64-bit register load of
           1..0xFFFFFFFF is the same value through the 32-bit form,
           which zero-extends (5/6 bytes instead of 7 or 10) *)
        out.(i) <- mk "mov" [| Option.get (low32 r); k |]
    | Ins { op = ("add" | "sub"); ops = [| r; "0" |]; _ } when reg_of r <> None && flags_dead labels a i ->
        drop.(i) <- true
    | Ins { op = "and"; ops = [| r; k |]; _ } when i > 0 && reg_of r <> None ->
        (match a.(i - 1) with
         | Ins { op = "and"; ops = [| r'; k' |]; _ } when r = r' && k = k' && not drop.(i - 1) -> drop.(i) <- true
         | _ -> ())
    | _ -> ()
  done;
  let r = ref [] in
  Array.iteri (fun i l -> if not drop.(i) then r := l :: !r) out;
  Array.of_list (List.rev !r)

(* hark sla-size r20m SA_PUSH_IMM (default on; =0 off): last textual
   step.  [mov r32, k] with 0 <= k <= 127 and [mov r64, k] with
   -128 <= k <= 127 become [push k; pop r64] (6A ib + 58+r: 3 bytes,
   4 with REX for r8..r15) instead of 5/6/7 bytes.  push imm8
   sign-extends to 64 bits, so the r32 form is limited to k >= 0, where
   sign and zero extension agree.  Neither push nor pop touches flags.
   The pair stores 8 bytes just below rsp and reloads them at once;
   generated code never keeps data below rsp (no red zone: no [rsp-N]
   operand) and never writes rsp other than push/pop/sub/add/leave, so
   that store cannot clobber anything live. *)
(* hark sla-size r20m SA_XCHG (default on; =0 off): mov d, s between
   two 64-bit registers one of which is rax, with s dead after it (the
   same backward liveness reg_pass/retarget use), becomes xchg d, s:
   d gets s's value as before, and s only receives d's old value where
   nothing reads s again.  2 bytes (REX.W 90+r) instead of 3; no flags. *)
let xchg_pass (a : line array) =
  if Sys.getenv_opt "SA_XCHG" = Some "0" then a else begin
    let labels = label_index a in
    let (_, _, live_out) = reg_live a labels in
    Array.mapi
      (fun i l ->
         match l with
         | Ins { op = "mov"; ops = [| d; s |]; _ } when is_full64 d && is_full64 s && d <> s ->
             let fd = fst (Option.get (reg_of d)) and fs = fst (Option.get (reg_of s)) in
             if (fd = 0 || fs = 0) && live_out i land bit fs = 0 then mk "xchg" [| d; s |] else l
         | _ -> l)
      a
  end

let pushimm_pass ?(entry = false) (a : line array) =
  let push_imm = Sys.getenv_opt "SA_PUSH_IMM" <> Some "0" in
  let abs32 = Sys.getenv_opt "SA_ABS32_K" <> Some "0" in
  let ep_on = Sys.getenv_opt "SA_EPI_STUB" <> Some "0" in
  let pr_on = entry && Sys.getenv_opt "SA_PRO_STUB" <> Some "0" in
  let narrow = Sys.getenv_opt "SA_NARROW" <> Some "0" in
  let is_dec k =
    let n = String.length k in
    let st = if n > 0 && k.[0] = '-' then 1 else 0 in
    n > st && n - st <= 4
    && (let ok = ref true in
        for i = st to n - 1 do if k.[i] < '0' || k.[i] > '9' then ok := false done;
        !ok) in
  let is_sym c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' in
  let pop_len r = if String.length r >= 2 && r.[0] = 'r' && r.[1] >= '0' && r.[1] <= '9' then 2 else 1 in
  let out = ref [] in
  (* SA_PRO_STUB: the entry run [push rax (pad); push cs...; push rbp;
     mov rbp, rsp] becomes [call sa_pr_<cs>]; the call stores the return
     address where the pad push stored rax (a slot nothing reads: the
     optimized path only reaches the frame through [rbp-N] and the
     epilogue pops it into rcx), the stub pushes the same registers,
     sets rbp, and returns with push [rsp+8k]; ret (call/ret stay
     paired).  The stack, rbp and every register but the dead pad value
     are as before. *)
  let start =
    if not pr_on then 0 else begin
      let n = Array.length a in
      let i = ref 0 in
      while !i < n && (match a.(!i) with Lab _ | Raw _ -> true | _ -> false) do incr i done;
      let j = ref (!i + 1) and cs = ref [] in
      if !i < n && (match a.(!i) with Ins { op = "push"; ops = [| "rax" |]; _ } -> true | _ -> false) then begin
        while !j < n && (match a.(!j) with
                         | Ins { op = "push"; ops = [| ("rbx" | "r12" | "r13" | "r14" | "r15") as r |]; _ } ->
                             cs := r :: !cs; true
                         | _ -> false) do incr j done;
        let cs = List.rev !cs in
        let bytes = 1 + List.fold_left (fun s r -> s + pop_len r) 0 cs + 1 + 3 in
        if !j + 1 < n && bytes > 5
           && (match a.(!j), a.(!j + 1) with
               | Ins { op = "push"; ops = [| "rbp" |]; _ }, Ins { op = "mov"; ops = [| "rbp"; "rsp" |]; _ } -> true
               | _ -> false)
        then begin
          let key = String.concat "_" cs in
          Hashtbl.replace pro_stubs key cs;
          for k = 0 to !i - 1 do out := a.(k) :: !out done;
          out := mk "call" [| "sa_pr_" ^ key |] :: !out;
          !j + 2
        end else 0
      end else 0
    end in
  if start = 0 then out := [];
  for idx = start to Array.length a - 1 do
    let l = a.(idx) in
    match l with
    | Ins { op = "mov"; ops = [| r; k |]; _ }
      when push_imm && is_dec k
           && (match reg_of r with
               | Some (f, 1) -> f < 14 && (let v = int_of_string k in v >= 0 && v <= 127)
               | Some (f, 0) -> f < 14 && (let v = int_of_string k in v >= -128 && v <= 127)
               | _ -> false) ->
        let f = fst (Option.get (reg_of r)) in
        out := mk "pop" [| fam_names.(f).(0) |]
               :: mk "push" [| string_of_int (int_of_string k) |] :: !out
    | Ins { op = "lea"; ops = [| r; m |]; _ }
      when abs32 && is_full64 r
           && String.length m > 12 && String.sub m 0 12 = "[rip + sa_k_"
           && m.[String.length m - 1] = ']'
           && String.for_all is_sym (String.sub m 7 (String.length m - 8)) ->
        (* hark sla-size r20m SA_ABS32_K: the address of a read-only
           constant as a 32-bit absolute immediate (R_X86_64_32, 5/6
           bytes instead of the 7-byte rip-relative lea).  Every SLA link
           is static non-PIE (image below 4 GiB); a PIE link would fail
           loudly on the relocation, never run wrong. *)
        let f = fst (Option.get (reg_of r)) in
        out := mk "mov" [| fam_names.(f).(1); "OFFSET " ^ String.sub m 7 (String.length m - 8) |] :: !out
    | Ins { op = "movzx"; ops = [| r; src |]; _ }
      when narrow && is_full64 r
           && (match reg_of src with
               | Some (f, (2 | 3)) -> f < 14
               | Some _ -> false
               | None -> (String.length src > 9 && String.sub src 0 9 = "byte ptr ")
                         || (String.length src > 9 && String.sub src 0 9 = "word ptr ")) ->
        (* hark sla-size r20m SA_NARROW: movzx r64 -> movzx r32 (the
           32-bit form zero-extends to 64 bits; no REX.W) *)
        let f = fst (Option.get (reg_of r)) in
        out := mk "movzx" [| fam_names.(f).(1); src |] :: !out
    | Ins { op = "and"; ops = [| r; k |]; _ }
      when narrow && is_full64 r && String.length k > 0 && String.length k <= 10
           && String.for_all (fun c -> c >= '0' && c <= '9') k
           && (match int_of_string_opt k with Some v -> v >= 0 && v <= 0x7FFFFFFF | None -> false) ->
        (* SA_NARROW: and r64, k with 0 <= k < 2^31: the result is below
           2^31 either way, so value (zero-extended) and flags (ZF, SF=0,
           PF, CF=OF=0) are the same through the 32-bit form *)
        let f = fst (Option.get (reg_of r)) in
        out := mk "and" [| fam_names.(f).(1); k |] :: !out
    | Ins { op = "ret"; ops = [||]; _ } when ep_on ->
        (* hark sla-size r20m SA_EPI_STUB: a [leave|pop ...]+ ret tail
           worth more than 5 bytes becomes jmp sa_ep_<seq>, a shared stub
           holding exactly that sequence and the ret *)
        let rec take acc = function
          | (Ins { op = "leave"; ops = [||]; _ }) :: rest -> take ("L" :: acc) rest
          | (Ins { op = "pop"; ops = [| r |]; _ }) :: rest when is_full64 r || r = "rbp" ->
              take ((if r = "rbp" then "bp" else r) :: acc) rest
          | rest -> (acc, rest) in
        let (seq, rest) = take [] !out in
        let bytes = 1 + List.fold_left (fun s x -> s + (if x = "L" || x = "bp" then 1 else pop_len x)) 0 seq in
        if bytes > 5 then begin
          let key = String.concat "_" seq in
          Hashtbl.replace epi_stubs key seq;
          out := mk "jmp" [| "sa_ep_" ^ key |] :: rest
        end else out := l :: !out
    | _ -> out := l :: !out
  done;
  Array.of_list (List.rev !out)

let optimize (text : string) : string =
  let lines = String.split_on_char '\n' text in
  let trailing_nl = String.length text > 0 && text.[String.length text - 1] = '\n' in
  let lines = if trailing_nl then List.rev (List.tl (List.rev lines)) else lines in
  let a = Array.of_list (List.map parse_line lines) in
  (* bail out on any frame-pointer use other than [rbp-N] operands and
     the standard prologue/epilogue: such code could reach slots
     through a computed address *)
  let rbp_ok = function
    | Ins { op = ("push" | "pop"); ops = [| "rbp" |]; _ } -> true
    | Ins { op = "mov"; ops = [| "rbp"; "rsp" |]; _ } -> true
    | Ins { ops; _ } ->
        Array.for_all
          (fun o ->
             regs_of o land bit f_rbp = 0
             || (slot_in o <> None
                 && (let i = Option.get (find_sub o "[rbp-") in
                     regs_of (String.sub o 0 i) land bit f_rbp = 0
                     && (let j = String.index_from o i ']' in
                         regs_of (String.sub o (j + 1) (String.length o - j - 1)) land bit f_rbp = 0))))
          ops
    | _ -> true
  in
  if not (Array.for_all rbp_ok a) then begin
    begin
      let a = pushimm_pass a in
      let b = Buffer.create (String.length text) in
      Array.iter (fun l -> Buffer.add_string b (render l); Buffer.add_char b '\n') a;
      if not trailing_nl && Buffer.length b > 0 then Buffer.truncate b (Buffer.length b - 1);
      Buffer.contents b
    end
  end else
  let a = zero_pass a in
  let a = if cs_preserve_all then dead_pass a else a in
  let cand = make_cand a in
  let a = dse_pass cand (fwd_pass cand a) in
  let a = ref a in
  for _ = 1 to 2 do
    a := reg_pass !a;
    a := dse_pass cand (fwd_pass cand !a);
    a := retarget_pass !a
  done;
  a := promote_pass cand !a;
  for _ = 1 to 2 do
    a := reg_pass !a;
    a := retarget_pass !a
  done;
  if cs_preserve_all then begin
    a := remat_pass cand !a;
    a := dse_pass cand (fwd_pass cand !a);
    a := reg_pass !a;
    if Sys.getenv_opt "SA_REMAT" <> Some "0" then a := retarget_pass !a;
    a := frame_pass !a;
    a := dead_pass !a;
    a := peep_pass !a;
    a := frame_sort_pass !a;
    a := noframe_pass !a;
    a := rsp_pass !a;
    a := xchg_pass !a
  end;
  a := pushimm_pass ~entry:true !a;
  let b = Buffer.create (String.length text) in
  Array.iter (fun l -> Buffer.add_string b (render l); Buffer.add_char b '\n') !a;
  if not trailing_nl && Buffer.length b > 0 then Buffer.truncate b (Buffer.length b - 1);
  Buffer.contents b
