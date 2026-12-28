(* Direct .o emission, U1: parser + ADT + shape classification for
   the object-mode .s subset (docs/OBJECT_MODE.md, route (a)).

   The object emitter's output surface is closed: user functions
   plus read-only constants, a bounded register set, three
   relocation kinds.  This module parses that Intel-syntax subset
   into a structured ADT designed as the emission target for a
   future IR-direct route, and classifies every instruction into a
   shape key (mnemonic + operand kinds) so corpus coverage and
   whole-unit fallback can be measured before any encoder exists.

   Contract: any line outside the subset is a whole-unit
   [Fallback] carrying the line number and text; the parser never
   partially succeeds and never raises on bad input.  Displacement
   and immediate values are preserved exactly (disp8/disp32
   boundaries, [rbp+0] needing disp8=0 and [rsp] needing SIB are
   encoder concerns; normalising here would lose them). *)

type reg = { rname : string; rwidth : int (* bits; 128 = xmm *);
             rindex : int (* architectural index 0..15; st(i) = i *) }

type mem = {
  mwidth : int; (* operand size bits from ptr qualifier, 0 = none *)
  mbase : reg option;
  mindex : (reg * int) option; (* index reg, scale 1/2/4/8 *)
  mdisp : int64;
  mrip_label : string option;
  mlabel : string option; (* absolute label inside brackets *)
}

type operand =
  | Reg of reg
  | Imm of int64
  | Label of string
  | Mem of mem

type directive =
  | D_intel_syntax
  | D_text
  | D_section of string
  | D_globl of string
  | D_weak of string
  | D_type of string * string
  | D_set of string * string
  | D_p2align of int
  | D_ascii of string (* decoded bytes *)
  | D_byte of int
  | D_quad_imm of int64
  | D_quad_label of string
  | D_fill of int * int * int (* count, size, value *)
  | D_data of int * int64 list (* element size bytes, values (.long/.word) *)
  | D_zero of int
  | D_align of int (* byte alignment (.align) *)

type item =
  | Label_def of string
  | Inst of { mnem : string; prefix : string option;
              ops : operand list; line : int }
  | Directive of directive

type fallback = { fb_line : int; fb_text : string; fb_why : string }

exception Fallback of fallback

let fallback line text why = raise (Fallback { fb_line = line; fb_text = text; fb_why = why })

(* ---- registers ---- *)

let reg_table : (string, reg) Hashtbl.t =
  let t = Hashtbl.create 96 in
  let add width names =
    (* each width list is in architectural index order *)
    List.iteri
      (fun i n -> Hashtbl.replace t n { rname = n; rwidth = width; rindex = i })
      names
  in
  add 64 [ "rax"; "rcx"; "rdx"; "rbx"; "rsp"; "rbp"; "rsi"; "rdi";
           "r8"; "r9"; "r10"; "r11"; "r12"; "r13"; "r14"; "r15" ];
  add 32 [ "eax"; "ecx"; "edx"; "ebx"; "esp"; "ebp"; "esi"; "edi";
           "r8d"; "r9d"; "r10d"; "r11d"; "r12d"; "r13d"; "r14d"; "r15d" ];
  add 16 [ "ax"; "cx"; "dx"; "bx"; "sp"; "bp"; "si"; "di";
           "r8w"; "r9w"; "r10w"; "r11w"; "r12w"; "r13w"; "r14w"; "r15w" ];
  add 8 [ "al"; "cl"; "dl"; "bl"; "spl"; "bpl"; "sil"; "dil";
          "r8b"; "r9b"; "r10b"; "r11b"; "r12b"; "r13b"; "r14b"; "r15b" ];
  (* high-byte regs share indices 4-7 with spl/bpl/sil/dil and
     are only encodable without a REX prefix; obj_encode
     rejects any REX-requiring combination (fallback to as) *)
  List.iter
    (fun (n, i) -> Hashtbl.replace t n { rname = n; rwidth = 8; rindex = i })
    [ ("ah", 4); ("ch", 5); ("dh", 6); ("bh", 7) ];
  add 128 [ "xmm0"; "xmm1"; "xmm2"; "xmm3"; "xmm4"; "xmm5"; "xmm6"; "xmm7";
           "xmm8"; "xmm9"; "xmm10"; "xmm11"; "xmm12"; "xmm13"; "xmm14"; "xmm15" ];
  t

let find_reg s = Hashtbl.find_opt reg_table s

(* ADT scratch: interned operand values.  Reg operands and small
   immediates repeat millions of times in a corpus unit; sharing
   the immutable variant box removes one allocation per operand
   occurrence.  Mem/Label operands stay per-occurrence (their
   payload differs), as do ops lists and Inst records. *)
let reg_operand_table : (string, operand) Hashtbl.t =
  let t = Hashtbl.create 96 in
  Hashtbl.iter (fun name r -> Hashtbl.replace t name (Reg r)) reg_table;
  t

let st_operands =
  Array.init 8 (fun i ->
      Reg { rname = "st" ^ string_of_int i; rwidth = 80; rindex = i })

let imm_cache =
  Array.init 513 (fun i -> Imm (Int64.of_int (i - 256)))

let imm_operand v =
  if v >= -256L && v <= 256L then imm_cache.(Int64.to_int v + 256)
  else Imm v

let imm_operand_int v =
  if v >= -256 && v <= 256 then imm_cache.(v + 256)
  else Imm (Int64.of_int v)

(* Mem construction shared by generic/fast paths.  Note: an
   intern cache for base+disp operands was tried on this line
   and removed: it cut minor allocation ~25% but cost ~30%
   CPU in A/B (random probes into a 16k-slot table + scattered
   major-heap records vs sequential minor-heap allocation).
   Allocation is not the encode bottleneck; do not re-add
   without a cache-local design. *)
let mem_operand width base index disp rip_label label =
  Mem { mwidth = width; mbase = base; mindex = index; mdisp = disp;
        mrip_label = rip_label; mlabel = label }

(* ---- small string helpers (allocation-light) ---- *)

let trim s =
  let n = String.length s in
  let i = ref 0 and j = ref (n - 1) in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\r') do incr i done;
  while !j >= !i && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\r') do decr j done;
  if !j < !i then ""
  else if !i = 0 && !j = n - 1 then s
  else String.sub s !i (!j - !i + 1)

let starts_with s p = String.starts_with ~prefix:p s

let is_ident_start c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_' || c = '.'
  || c = '$'

let is_ident c = is_ident_start c || (c >= '0' && c <= '9')

let is_label s =
  String.length s > 0 && is_ident_start s.[0] && String.for_all is_ident s

let parse_imm s =
  (* decimal / 0x hex, optional sign; None if not a plain immediate *)
  let n = String.length s in
  if n = 0 then None
  else
    let neg, i =
      if s.[0] = '-' then (true, 1) else if s.[0] = '+' then (false, 1) else (false, 0)
    in
    if i >= n then None
    else if i + 1 < n && s.[i] = '0' && (s.[i + 1] = 'x' || s.[i + 1] = 'X') then
      let digits = String.sub s i (n - i) in
      (match Int64.of_string_opt digits with
       | Some v -> Some (if neg then Int64.neg v else v)
       | None -> None)
    else if (let ok = ref true in
             for k = i to n - 1 do
               if s.[k] < '0' || s.[k] > '9' then ok := false
             done;
             !ok) then
      (* accumulate modulo 2^64 so -9223372036854775808 and unsigned
         bit patterns above max_int round-trip exactly *)
      let acc = ref 0L in
      for k = i to n - 1 do
        acc := Int64.add (Int64.mul !acc 10L)
                 (Int64.of_int (Char.code s.[k] - Char.code '0'))
      done;
      Some (if neg then Int64.neg !acc else !acc)
    else None

(* split on top-level commas (not inside [] or quotes) *)
let split_ops s =
  if not (String.contains s ',') then [ trim s ]
  else
  let n = String.length s in
  let parts = ref [] in
  let depth = ref 0 and inq = ref false and start = ref 0 in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if !inq then begin
      (* backslash escapes the next char inside quotes: an escaped
         quote does not end the string (muse relay 66463) *)
      if c = '\\' then i := !i + 2
      else begin
        if c = '"' then inq := false;
        incr i
      end
    end
    else if c = '"' then (inq := true; incr i)
    else if c = '[' then (incr depth; incr i)
    else if c = ']' then (decr depth; incr i)
    else if c = ',' && !depth = 0 then begin
      parts := String.sub s !start (!i - !start) :: !parts;
      start := !i + 1;
      incr i
    end
    else incr i
  done;
  parts := String.sub s !start (n - !start) :: !parts;
  List.rev_map trim !parts

(* ---- operand parsing ---- *)

let parse_mem ~line ~text width inner =
  (* inner: terms joined by + / -, e.g. "rbp-8", "rip + sa_const_X",
     "rax + rax*8", "rax + 16", "rbx + rcx*4 - 32" *)
  let n = String.length inner in
  let base = ref None and index = ref None and disp = ref 0L in
  let rip_label = ref None and label = ref None in
  let i = ref 0 in
  let sign = ref 1L in
  let first = ref true in
  let skip_ws () =
    while !i < n && (inner.[!i] = ' ' || inner.[!i] = '\t') do incr i done
  in
  skip_ws ();
  if !i < n && inner.[!i] = '-' then (sign := -1L; incr i; skip_ws ());
  while !i < n do
    if not !first then begin
      skip_ws ();
      if !i >= n then fallback line text "trailing operator in mem operand";
      (match inner.[!i] with
       | '+' -> sign := 1L; incr i
       | '-' -> sign := -1L; incr i
       | _ -> fallback line text "expected + or - in mem operand");
      skip_ws ()
    end;
    first := false;
    if !i >= n then fallback line text "empty term in mem operand";
    (* one term: ident [* scale] | imm *)
    let start = !i in
    if is_ident_start inner.[!i] then begin
      while !i < n && is_ident inner.[!i] do incr i done;
      let name = String.sub inner start (!i - start) in
      skip_ws ();
      let scale =
        if !i < n && inner.[!i] = '*' then begin
          incr i; skip_ws ();
          let ds = !i in
          while !i < n && inner.[!i] >= '0' && inner.[!i] <= '9' do incr i done;
          if ds = !i then fallback line text "missing scale in mem operand";
          int_of_string (String.sub inner ds (!i - ds))
        end else 1
      in
      if name = "rip" then begin
        if scale <> 1 || !sign <> 1L then
          fallback line text "rip with scale/sign in mem operand";
        (* mark rip-relative; label term follows *)
        rip_label := Some ""
      end else
        match find_reg name with
        | Some r ->
            if scale = 1 && !sign = 1L && !base = None then base := Some r
            else if !index = None && !sign = 1L
                    && (scale = 1 || scale = 2 || scale = 4 || scale = 8)
            then index := Some (r, scale)
            else fallback line text "unsupported reg term in mem operand"
        | None ->
            if scale <> 1 then fallback line text "label with scale in mem operand";
            if !sign <> 1L then fallback line text "negated label in mem operand";
            if !rip_label = Some "" then rip_label := Some name
            else if !label = None then label := Some name
            else fallback line text "two labels in mem operand"
    end else begin
      while !i < n && inner.[!i] >= '0' && inner.[!i] <= '9' do incr i done;
      if start = !i then fallback line text "bad term in mem operand";
      let digits = String.sub inner start (!i - start) in
      match parse_imm digits with
      | Some v -> disp := Int64.add !disp (Int64.mul !sign v)
      | None -> fallback line text "bad disp in mem operand"
    end
  done;
  (match !rip_label with
   | Some "" -> fallback line text "rip without label in mem operand"
   | _ -> ());
  mem_operand width !base !index !disp !rip_label !label

let parse_operand ~line ~text s =
  let s = trim s in
  if s = "" then fallback line text "empty operand";
  (* size qualifier: byte/word/dword/qword ptr [...] *)
  let width, rest =
    let strip_q p w =
      (w, trim (String.sub s (String.length p)
                  (String.length s - String.length p)))
    in
    match s.[0] with
    | 'b' when starts_with s "byte ptr " -> strip_q "byte ptr " 8
    | 'w' when starts_with s "word ptr " -> strip_q "word ptr " 16
    | 'd' when starts_with s "dword ptr " -> strip_q "dword ptr " 32
    | 'q' when starts_with s "qword ptr " -> strip_q "qword ptr " 64
    | _ -> (0, s)
  in
  if rest <> "" && rest.[0] = '[' then begin
    let n = String.length rest in
    if n < 2 || rest.[n - 1] <> ']' then
      fallback line text "unterminated mem operand";
    parse_mem ~line ~text width (String.sub rest 1 (n - 2))
  end else if width <> 0 then
    fallback line text "ptr qualifier on non-mem operand"
  else if String.length s = 5 && String.sub s 0 3 = "st("
          && s.[3] >= '0' && s.[3] <= '7' && s.[4] = ')' then
    st_operands.(Char.code s.[3] - Char.code '0')
  else
    match Hashtbl.find_opt reg_operand_table s with
    | Some op -> op
    | None ->
        (match parse_imm s with
         | Some v -> imm_operand v
         | None ->
             if is_label s then Label s
             else fallback line text ("unknown operand: " ^ s))

(* ---- shape classification ---- *)

let reg_kind r =
  if r.rwidth = 128 then "xmm" else "r" ^ string_of_int r.rwidth

let operand_kind = function
  | Reg r -> reg_kind r
  | Imm _ -> "imm"
  | Label _ -> "label"
  | Mem m ->
      let w = if m.mwidth = 0 then "m" else "m" ^ string_of_int m.mwidth in
      let inner =
        match (m.mrip_label, m.mlabel, m.mbase, m.mindex) with
        | Some _, _, _, _ -> "rip+label"
        | _, Some _, None, None -> "label"
        | _, _, Some b, None ->
            if b.rname = "rbp" then "rbp+disp"
            else if b.rname = "rsp" then "rsp+disp"
            else "reg+disp"
        | _, _, Some _, Some _ -> "reg+reg*scale"
        | _, _, None, Some _ -> "reg*scale+disp"
        | _ -> "disp"
      in
      w ^ "[" ^ inner ^ "]"

let shape_of_inst mnem prefix ops =
  let p = match prefix with Some p -> p ^ " " | None -> "" in
  p ^ mnem ^ ":" ^ String.concat "," (List.map operand_kind ops)

(* ---- directives ---- *)

let decode_ascii ~line ~text s =
  (* s includes the surrounding quotes; quote/backslash/octal escapes *)
  let n = String.length s in
  if n < 2 || s.[0] <> '"' || s.[n - 1] <> '"' then
    fallback line text "bad .ascii string";
  let b = Buffer.create n in
  let i = ref 1 in
  while !i < n - 1 do
    let c = s.[!i] in
    if c = '\\' then begin
      if !i + 1 >= n - 1 then fallback line text "bad escape in .ascii";
      let e = s.[!i + 1] in
      if e = '"' then (Buffer.add_char b '"'; i := !i + 2)
      else if e = '\\' then (Buffer.add_char b '\\'; i := !i + 2)
      else if e = 'n' then (Buffer.add_char b '\n'; i := !i + 2)
      else if e = 't' then (Buffer.add_char b '\t'; i := !i + 2)
      else if e = 'r' then (Buffer.add_char b '\r'; i := !i + 2)
      else if e >= '0' && e <= '7' then begin
        (* GAS octal escape: 1-3 digits *)
        let v = ref (Char.code e - 48) and k = ref 2 in
        while !k <= 3 && !i + !k < n - 1
              && s.[!i + !k] >= '0' && s.[!i + !k] <= '7' do
          v := !v * 8 + (Char.code s.[!i + !k] - 48);
          incr k
        done;
        Buffer.add_char b (Char.chr (!v land 0xff));
        i := !i + !k
      end else fallback line text "unknown escape in .ascii"
    end else begin
      Buffer.add_char b c;
      incr i
    end
  done;
  Buffer.contents b

let parse_directive ~line ~text s =
  (* s starts with '.' *)
  let sp =
    match String.index_opt s ' ' with
    | Some i -> i
    | None -> (match String.index_opt s '\t' with Some i -> i | None -> String.length s)
  in
  let name = String.sub s 0 sp in
  let arg = trim (String.sub s sp (String.length s - sp)) in
  match name with
  | ".intel_syntax" ->
      if arg = "noprefix" then D_intel_syntax
      else fallback line text "unsupported .intel_syntax form"
  | ".text" -> if arg = "" then D_text else fallback line text ".text with args"
  | ".section" ->
      (* .section .rodata | .section .note.GNU-stack,"",@progbits *)
      let sec = match String.index_opt arg ',' with
        | Some i -> trim (String.sub arg 0 i)
        | None -> arg
      in
      (* section flags/type args are not modelled: only the
         no-arg form and the GNU-stack note form are accepted,
         anything else falls back rather than silently using
         fixed section properties *)
      let args_ok =
        arg = sec
        || (sec = ".note.GNU-stack"
            && (arg = ".note.GNU-stack,\"\",@progbits"
                || arg = ".note.GNU-stack, \"\", @progbits"))
      in
      if args_ok && sec <> "" && sec.[0] = '.'
         && String.for_all (fun c -> is_ident c || c = '-') sec
      then D_section sec
      else fallback line text "bad .section"
  | ".globl" ->
      if is_label arg then D_globl arg else fallback line text "bad .globl"
  | ".weak" ->
      if is_label arg then D_weak arg else fallback line text "bad .weak"
  | ".type" ->
      (match split_ops arg with
       | [ a; b ] when is_label a -> D_type (a, b)
       | _ -> fallback line text "bad .type")
  | ".set" ->
      (match split_ops arg with
       | [ a; b ] when is_label a && is_label b -> D_set (a, b)
       | _ -> fallback line text "bad .set")
  | ".p2align" ->
      (match parse_imm arg with
       | Some v when v >= 0L && v <= 16L -> D_p2align (Int64.to_int v)
       | _ -> fallback line text "bad .p2align")
  | ".ascii" -> D_ascii (decode_ascii ~line ~text arg)
  | ".byte" ->
      let vals =
        List.map
          (fun a ->
             match parse_imm a with
             | Some v when v >= -128L && v <= 255L -> v
             | _ -> fallback line text "bad .byte")
          (split_ops arg)
      in
      (match vals with
       | [ v ] -> D_byte (Int64.to_int v land 0xff)
       | _ -> D_data (1, vals))
  | ".quad" ->
      (match split_ops arg with
       | [ a ] ->
           (match parse_imm a with
            | Some v -> D_quad_imm v
            | None ->
                if is_label a then D_quad_label a
                else fallback line text "bad .quad")
       | vals ->
           D_data (8,
             List.map
               (fun a ->
                  match parse_imm a with
                  | Some v -> v
                  | None -> fallback line text "bad .quad")
               vals))
  | ".long" | ".int" | ".word" | ".short" | ".value" ->
      let size = if name = ".long" || name = ".int" then 4 else 2 in
      let vals =
        List.map
          (fun a ->
             match parse_imm a with
             | Some v -> v
             | None -> fallback line text ("bad " ^ name))
          (split_ops arg)
      in
      D_data (size, vals)
  | ".zero" | ".space" | ".skip" ->
      (match parse_imm arg with
       | Some v when v >= 0L && v <= 1073741824L -> D_zero (Int64.to_int v)
       | _ -> fallback line text "bad .zero")
  | ".align" ->
      (match parse_imm arg with
       | Some v when v >= 1L && v <= 65536L -> D_align (Int64.to_int v)
       | _ -> fallback line text "bad .align")
  | ".fill" ->
      (match split_ops arg with
       | [ a; b; c ] ->
           (match (parse_imm a, parse_imm b, parse_imm c) with
            | Some x, Some y, Some z
              when x >= 0L && x <= 16777216L && y >= 1L && y <= 8L ->
                D_fill (Int64.to_int x, Int64.to_int y, Int64.to_int z)
            | _ -> fallback line text "bad .fill")
       | _ -> fallback line text "bad .fill")
  | _ -> fallback line text ("unknown directive " ^ name)

(* ---- instruction mnemonics in the object subset ---- *)

let known_mnem =
  let t = Hashtbl.create 128 in
  List.iter (fun m -> Hashtbl.replace t m ())
    [ "mov"; "movabs"; "movzx"; "movsx"; "movsxd"; "lea"; "push"; "pop";
      "call"; "ret"; "leave"; "jmp"; "nop"; "pause"; "hlt"; "int"; "int3";
      "add"; "adc"; "sub"; "sbb"; "imul"; "mul"; "idiv"; "div";
      "neg"; "not"; "inc"; "dec";
      "and"; "or"; "xor"; "shl"; "shr"; "sar";
      "rol"; "ror"; "rcl"; "rcr";
      "cmp"; "test"; "xchg"; "cmpxchg"; "xadd";
      "bt"; "bts"; "btr"; "btc";
      "bsf"; "bsr"; "popcnt"; "lzcnt"; "tzcnt"; "bswap";
      "cqo"; "cdq"; "cwd"; "cltq"; "cbtw";
      "syscall"; "ud2"; "rdtsc"; "mfence"; "sfence"; "lfence";
      "cld"; "std";
      "movq"; "movd"; "movsd"; "movss"; "xorps"; "xorpd";
      "movaps"; "movapd"; "movups"; "movupd"; "movdqa"; "movdqu";
      "addsd"; "subsd"; "mulsd"; "divsd"; "minsd"; "maxsd";
      "addss"; "subss"; "mulss"; "divss"; "minss"; "maxss";
      "addps"; "addpd"; "mulps"; "mulpd"; "subps"; "subpd";
      "andps"; "andpd"; "orps"; "orpd";
      "ucomisd"; "comisd"; "ucomiss"; "comiss";
      "cvtsi2sd"; "cvtsi2ss"; "cvttsd2si"; "cvtsd2si";
      "cvttss2si"; "cvtss2si"; "cvtss2sd"; "cvtsd2ss";
      "sqrtsd"; "sqrtss"; "roundsd"; "roundss";
      "movsb"; "movsw"; "movsl"; "movsq";
      "stosb"; "stosw"; "stosl"; "stosq";
      "lodsb"; "lodsw"; "lodsl"; "lodsq";
      "scasb"; "scasq"; "cmpsb"; "cmpsq";
      "fld"; "fstp"; "fst"; "fild"; "fistp";
      "fld1"; "fldz"; "fldln2"; "fldlg2"; "fldl2e"; "fldl2t"; "fldpi";
      "fyl2x"; "fpatan"; "fptan"; "fsqrt"; "fmul"; "faddp"; "fsubp";
      "fmulp"; "fdivp"; "fadd"; "fsub"; "fdiv" ];
  (* cc families: j<cc>, set<cc>, cmov<cc> *)
  let ccs = [ "e"; "ne"; "z"; "nz"; "l"; "le"; "g"; "ge"; "b"; "be";
              "a"; "ae"; "s"; "ns"; "o"; "no"; "p"; "np";
              "c"; "nc"; "nae"; "nb"; "na"; "nbe"; "pe"; "po";
              "nge"; "nl"; "ng"; "nle" ] in
  List.iter
    (fun cc ->
       List.iter (fun p -> Hashtbl.replace t (p ^ cc) ())
         [ "j"; "set"; "cmov" ])
    ccs;
  t

(* ---- line parser ---- *)

(* Strip a trailing # comment (not inside quotes). *)
let strip_comment s =
  if not (String.contains s '#') then s
  else
  let n = String.length s in
  let inq = ref false in
  let cut = ref n in
  let i = ref 0 in
  while !i < n && !cut = n do
    let c = s.[!i] in
    if !inq then begin
      (* backslash escapes the next char inside quotes: in
         .ascii "a\"#b" the escaped quote does not end the
         string, so the # is data, not a comment (relay 66463) *)
      if c = '\\' then i := !i + 2
      else begin
        if c = '"' then inq := false;
        incr i
      end
    end
    else if c = '"' then (inq := true; incr i)
    else if c = '#' then cut := !i
    else incr i
  done;
  if !cut = n then s else String.sub s 0 !cut

(* Parse one source line into 0..n items (label + rest on one line).
   Raises Fallback on anything outside the subset. *)
let parse_line ~line raw =
  let s = trim (strip_comment raw) in
  if s = "" then []
  else begin
    (* optional leading label(s): ident ':' *)
    let items = ref [] in
    let rest = ref s in
    let rec labels () =
      let r = !rest in
      let n = String.length r in
      if n > 0 && is_ident_start r.[0] then begin
        let i = ref 0 in
        while !i < n && is_ident r.[!i] do incr i done;
        if !i < n && r.[!i] = ':' then begin
          items := Label_def (String.sub r 0 !i) :: !items;
          rest := trim (String.sub r (!i + 1) (n - !i - 1));
          labels ()
        end
      end
    in
    labels ();
    let r = !rest in
    if r = "" then List.rev !items
    else if r.[0] = '.' then
      List.rev (Directive (parse_directive ~line ~text:raw r) :: !items)
    else begin
      (* instruction: [prefix] mnem [operands] *)
      let n = String.length r in
      let i = ref 0 in
      while !i < n && r.[!i] <> ' ' && r.[!i] <> '\t' do incr i done;
      let w1 = String.sub r 0 !i in
      let prefix, mnem, ops_str =
        if w1 = "lock" || w1 = "rep" || w1 = "repne" || w1 = "repe" then begin
          let rest1 = trim (String.sub r !i (n - !i)) in
          let m = String.length rest1 in
          let j = ref 0 in
          while !j < m && rest1.[!j] <> ' ' && rest1.[!j] <> '\t' do incr j done;
          (Some w1, String.sub rest1 0 !j,
           trim (String.sub rest1 !j (m - !j)))
        end else
          (None, w1, trim (String.sub r !i (n - !i)))
      in
      if not (Hashtbl.mem known_mnem mnem) then
        fallback line raw ("unknown mnemonic " ^ mnem);
      let ops =
        if ops_str = "" then []
        else List.map (parse_operand ~line ~text:raw) (split_ops ops_str)
      in
      List.rev (Inst { mnem; prefix; ops; line } :: !items)
    end
  end

(* ---- strict slice fast path ----
   The generic line parser above allocates several substrings and
   ref cells per line; on a large object unit that dominated the
   direct-.o write stage (parse ~1.9s vs encode ~0.4s on an
   818k-line unit, 156M words allocated).  This path parses a line
   in place over the source slice, recursively with no ref cells
   or bound tuples: mnemonic/register lookup is by slice hash
   against interned tables (no substring), immediates and
   displacements accumulate from the slice, and only label names
   (which the ADT must own) are copied.  Anything outside the
   strict shape returns [None] and the caller re-runs the generic
   parser on that line, so error text, fallback line numbers and
   acceptance are exactly the generic parser's; the fast path
   must never accept a line the generic parser would reject or
   parse differently.  Lines containing '#' or '"' (comments /
   .ascii) always take the generic path. *)

exception Bail

(* Loop helpers are top-level with explicit parameters: a
   capturing local [go] allocates a closure on every call, and
   these run per instruction/operand on the direct-.o path. *)
let rec slice_hash_go src hi i h =
  if i >= hi then h
  else slice_hash_go src hi (i + 1) ((h * 33) lxor Char.code (String.unsafe_get src i))

let slice_hash src lo hi = slice_hash_go src hi lo 5381

let rec slice_eq_go src lo s n i =
  i >= n || (String.unsafe_get src (lo + i) = String.unsafe_get s i && slice_eq_go src lo s n (i + 1))

let slice_eq src lo hi s =
  let n = String.length s in
  hi - lo = n && slice_eq_go src lo s n 0

let make_slice_table entries =
  let buckets = Array.make 512 [] in
  List.iter
    (fun (name, v) ->
       let b = slice_hash name 0 (String.length name) land 511 in
       buckets.(b) <- (name, v) :: buckets.(b))
    entries;
  buckets

(* Sentinel return instead of [option]: a hit used to allocate a
   [Some] box (2 words) per mnemonic/register lookup, several per
   instruction line.  Miss returns the caller's sentinel itself,
   so callers test physical equality (or emptiness for strings);
   sentinels must not occur as table values. *)
let rec slice_table_find_go sentinel src lo hi = function
  | [] -> sentinel
  | (name, v) :: rest ->
      if slice_eq src lo hi name then v
      else slice_table_find_go sentinel src lo hi rest

let slice_table_find sentinel buckets src lo hi =
  slice_table_find_go sentinel src lo hi
    buckets.(slice_hash src lo hi land 511)

let no_reg = { rname = ""; rwidth = 0; rindex = -1 }
let no_operand = Label ""

let reg_slice_table =
  make_slice_table
    (Hashtbl.fold (fun name r acc -> (name, r) :: acc) reg_table [])

let reg_operand_slice_table =
  make_slice_table
    (Hashtbl.fold (fun name op acc -> (name, op) :: acc)
       reg_operand_table [])

let mnem_slice_table =
  make_slice_table
    (Hashtbl.fold (fun name () acc -> (name, name) :: acc) known_mnem [])


(* Hot slice dispatch (AR encode): mnemonic/register lookup by
   slice hash walks every character plus a bucket chain, several
   times per instruction.  The corpus surface is concentrated
   (mov alone ~80% of insts; rbp/rax bases dominate mem ops),
   so pack a short slice into one int (length in bits 48+, bytes
   LE) and switch on it; misses fall through to the slice tables
   unchanged, so acceptance is identical.  Packed literals are
   generated from the names in the trailing comments. *)
let pack_slice src lo hi =
  match hi - lo with
  | 2 ->
      (2 lsl 48) lor Char.code (String.unsafe_get src lo)
      lor (Char.code (String.unsafe_get src (lo + 1)) lsl 8)
  | 3 ->
      (3 lsl 48) lor Char.code (String.unsafe_get src lo)
      lor (Char.code (String.unsafe_get src (lo + 1)) lsl 8)
      lor (Char.code (String.unsafe_get src (lo + 2)) lsl 16)
  | 4 ->
      (4 lsl 48) lor Char.code (String.unsafe_get src lo)
      lor (Char.code (String.unsafe_get src (lo + 1)) lsl 8)
      lor (Char.code (String.unsafe_get src (lo + 2)) lsl 16)
      lor (Char.code (String.unsafe_get src (lo + 3)) lsl 24)
  | 5 ->
      (5 lsl 48) lor Char.code (String.unsafe_get src lo)
      lor (Char.code (String.unsafe_get src (lo + 1)) lsl 8)
      lor (Char.code (String.unsafe_get src (lo + 2)) lsl 16)
      lor (Char.code (String.unsafe_get src (lo + 3)) lsl 24)
      lor (Char.code (String.unsafe_get src (lo + 4)) lsl 32)
  | 6 ->
      (6 lsl 48) lor Char.code (String.unsafe_get src lo)
      lor (Char.code (String.unsafe_get src (lo + 1)) lsl 8)
      lor (Char.code (String.unsafe_get src (lo + 2)) lsl 16)
      lor (Char.code (String.unsafe_get src (lo + 3)) lsl 24)
      lor (Char.code (String.unsafe_get src (lo + 4)) lsl 32)
      lor (Char.code (String.unsafe_get src (lo + 5)) lsl 40)
  | _ -> 0
let hot_mnem src lo hi =
  match pack_slice src lo hi with
  | 844424937893741 -> "mov"
  | 844424936514924 -> "lea"
  | 1125901725884771 -> "call"
  | 844424936711265 -> "add"
  | 844424937500003 -> "cmp"
  | 844424937500010 -> "jmp"
  | 844424937236595 -> "shl"
  | 1125901860562292 -> "test"
  | 1125901726477673 -> "imul"
  | 1407892334210925 -> "movzx"
  | 1125901659239792 -> "push"
  | 844424937500528 -> "pop"
  | 844424937760114 -> "ret"
  | 844424936584563 -> "sub"
  | 844424936713825 -> "and"
  | 844424937631608 -> "xor"
  | 1125901810429805 -> "movq"
  | 1815716239404909 -> "movabs"
  | _ -> ""

let hot_mnem_packed p =
  match p with
  | 844424937893741 -> "mov"
  | 844424936514924 -> "lea"
  | 1125901725884771 -> "call"
  | 844424936711265 -> "add"
  | 844424937500003 -> "cmp"
  | 844424937500010 -> "jmp"
  | 844424937236595 -> "shl"
  | 1125901860562292 -> "test"
  | 1125901726477673 -> "imul"
  | 1407892334210925 -> "movzx"
  | 1125901659239792 -> "push"
  | 844424937500528 -> "pop"
  | 844424937760114 -> "ret"
  | 844424936584563 -> "sub"
  | 844424936713825 -> "and"
  | 844424937631608 -> "xor"
  | 1125901810429805 -> "movq"
  | 1815716239404909 -> "movabs"
  | _ -> ""

let reg_rax = Hashtbl.find reg_table "rax"
let reg_rcx = Hashtbl.find reg_table "rcx"
let reg_rdx = Hashtbl.find reg_table "rdx"
let reg_rbx = Hashtbl.find reg_table "rbx"
let reg_rsp = Hashtbl.find reg_table "rsp"
let reg_rbp = Hashtbl.find reg_table "rbp"
let reg_rsi = Hashtbl.find reg_table "rsi"
let reg_rdi = Hashtbl.find reg_table "rdi"
let reg_r8 = Hashtbl.find reg_table "r8"
let reg_r9 = Hashtbl.find reg_table "r9"
let reg_r10 = Hashtbl.find reg_table "r10"
let reg_r11 = Hashtbl.find reg_table "r11"
let reg_r12 = Hashtbl.find reg_table "r12"
let reg_r13 = Hashtbl.find reg_table "r13"
let reg_r14 = Hashtbl.find reg_table "r14"
let reg_r15 = Hashtbl.find reg_table "r15"

let hot_reg_packed p =
  match p with
  | 844424938021234 -> reg_rax (* rax *)
  | 844424938021746 -> reg_rcx (* rcx *)
  | 844424938022002 -> reg_rdx (* rdx *)
  | 844424938021490 -> reg_rbx (* rbx *)
  | 844424937501554 -> reg_rsp (* rsp *)
  | 844424937497202 -> reg_rbp (* rbp *)
  | 844424937042802 -> reg_rsi (* rsi *)
  | 844424937038962 -> reg_rdi (* rdi *)
  | 562949953435762 -> reg_r8 (* r8 *)
  | 562949953436018 -> reg_r9 (* r9 *)
  | 844424933290354 -> reg_r10 (* r10 *)
  | 844424933355890 -> reg_r11 (* r11 *)
  | 844424933421426 -> reg_r12 (* r12 *)
  | 844424933486962 -> reg_r13 (* r13 *)
  | 844424933552498 -> reg_r14 (* r14 *)
  | 844424933618034 -> reg_r15 (* r15 *)
  | _ -> no_reg

let hot_reg src lo hi = hot_reg_packed (pack_slice src lo hi)

let op_rax = Hashtbl.find reg_operand_table "rax"
let op_rcx = Hashtbl.find reg_operand_table "rcx"
let op_rdx = Hashtbl.find reg_operand_table "rdx"
let op_rbx = Hashtbl.find reg_operand_table "rbx"
let op_rsp = Hashtbl.find reg_operand_table "rsp"
let op_rbp = Hashtbl.find reg_operand_table "rbp"
let op_rsi = Hashtbl.find reg_operand_table "rsi"
let op_rdi = Hashtbl.find reg_operand_table "rdi"
let op_r8 = Hashtbl.find reg_operand_table "r8"
let op_r9 = Hashtbl.find reg_operand_table "r9"
let op_r10 = Hashtbl.find reg_operand_table "r10"
let op_r11 = Hashtbl.find reg_operand_table "r11"
let op_r12 = Hashtbl.find reg_operand_table "r12"
let op_r13 = Hashtbl.find reg_operand_table "r13"
let op_r14 = Hashtbl.find reg_operand_table "r14"
let op_r15 = Hashtbl.find reg_operand_table "r15"
let op_eax = Hashtbl.find reg_operand_table "eax"
let op_ecx = Hashtbl.find reg_operand_table "ecx"
let op_edx = Hashtbl.find reg_operand_table "edx"
let op_ebx = Hashtbl.find reg_operand_table "ebx"
let op_esp = Hashtbl.find reg_operand_table "esp"
let op_ebp = Hashtbl.find reg_operand_table "ebp"
let op_esi = Hashtbl.find reg_operand_table "esi"
let op_edi = Hashtbl.find reg_operand_table "edi"
let op_al = Hashtbl.find reg_operand_table "al"
let op_cl = Hashtbl.find reg_operand_table "cl"
let op_dl = Hashtbl.find reg_operand_table "dl"
let op_bl = Hashtbl.find reg_operand_table "bl"
let op_sil = Hashtbl.find reg_operand_table "sil"
let op_dil = Hashtbl.find reg_operand_table "dil"

let hot_reg_operand_packed p =
  match p with
  | 844424938021234 -> op_rax (* rax *)
  | 844424938021746 -> op_rcx (* rcx *)
  | 844424938022002 -> op_rdx (* rdx *)
  | 844424938021490 -> op_rbx (* rbx *)
  | 844424937501554 -> op_rsp (* rsp *)
  | 844424937497202 -> op_rbp (* rbp *)
  | 844424937042802 -> op_rsi (* rsi *)
  | 844424937038962 -> op_rdi (* rdi *)
  | 562949953435762 -> op_r8 (* r8 *)
  | 562949953436018 -> op_r9 (* r9 *)
  | 844424933290354 -> op_r10 (* r10 *)
  | 844424933355890 -> op_r11 (* r11 *)
  | 844424933421426 -> op_r12 (* r12 *)
  | 844424933486962 -> op_r13 (* r13 *)
  | 844424933552498 -> op_r14 (* r14 *)
  | 844424933618034 -> op_r15 (* r15 *)
  | 844424938021221 -> op_eax (* eax *)
  | 844424938021733 -> op_ecx (* ecx *)
  | 844424938021989 -> op_edx (* edx *)
  | 844424938021477 -> op_ebx (* ebx *)
  | 844424937501541 -> op_esp (* esp *)
  | 844424937497189 -> op_ebp (* ebp *)
  | 844424937042789 -> op_esi (* esi *)
  | 844424937038949 -> op_edi (* edi *)
  | 562949953449057 -> op_al (* al *)
  | 562949953449059 -> op_cl (* cl *)
  | 562949953449060 -> op_dl (* dl *)
  | 562949953449058 -> op_bl (* bl *)
  | 844424937236851 -> op_sil (* sil *)
  | 844424937236836 -> op_dil (* dil *)
  | _ -> no_operand

let hot_reg_operand src lo hi =
  hot_reg_operand_packed (pack_slice src lo hi)

let is_ws c = c = ' ' || c = '\t' || c = '\r'

let rec skip_ws_fwd src i hi =
  if i < hi && is_ws (String.unsafe_get src i) then skip_ws_fwd src (i + 1) hi else i

let rec skip_ws_bwd src lo i =
  if i > lo && is_ws (String.unsafe_get src (i - 1)) then skip_ws_bwd src lo (i - 1) else i

let rec parse_hex64_go src hi k acc =
  if k >= hi then acc
  else begin
    let c = String.unsafe_get src k in
    let d =
      if c >= '0' && c <= '9' then Char.code c - 48
      else if c >= 'a' && c <= 'f' then Char.code c - 87
      else if c >= 'A' && c <= 'F' then Char.code c - 55
      else -1
    in
    if d < 0 then raise Bail
    else parse_hex64_go src hi (k + 1)
           (Int64.add (Int64.shift_left acc 4) (Int64.of_int d))
  end

let rec parse_hex_go src hi k acc =
  if k >= hi then Int64.of_int acc
  else begin
    let c = String.unsafe_get src k in
    let d =
      if c >= '0' && c <= '9' then Char.code c - 48
      else if c >= 'a' && c <= 'f' then Char.code c - 87
      else if c >= 'A' && c <= 'F' then Char.code c - 55
      else -1
    in
    if d < 0 then raise Bail
    else if acc > max_int / 16 then parse_hex64_go src hi k (Int64.of_int acc)
    else parse_hex_go src hi (k + 1) (acc * 16 + d)
  end

let rec parse_dec64_go src hi k acc =
  if k >= hi then acc
  else begin
    let c = String.unsafe_get src k in
    if c < '0' || c > '9' then raise Bail
    else parse_dec64_go src hi (k + 1)
           (Int64.add (Int64.mul acc 10L)
              (Int64.of_int (Char.code c - 48)))
  end

let rec parse_dec_go src hi k acc =
  if k >= hi then Int64.of_int acc
  else begin
    let c = String.unsafe_get src k in
    if c < '0' || c > '9' then raise Bail
    else if acc > (max_int - 9) / 10 then
      parse_dec64_go src hi k (Int64.of_int acc)
    else parse_dec_go src hi (k + 1) (acc * 10 + Char.code c - 48)
  end

(* Direct int64, [Bail] on any deviation: callers only reach
   here for digit/sign-led slices (labels are ident-led, disjoint),
   and both callers turned [None] into [Bail] anyway, so the
   [Some] box per immediate was pure waste. *)
let parse_imm_body src hi i neg =
  if i >= hi then raise Bail
  else if i + 1 < hi && String.unsafe_get src i = '0'
          && (String.unsafe_get src (i + 1) = 'x' || String.unsafe_get src (i + 1) = 'X') then begin
    (* generic path uses Int64.of_string_opt, whose overflow
       behaviour we do not mirror: bail on long hex *)
    if hi - (i + 2) = 0 || hi - (i + 2) > 15 then raise Bail;
    (* native-int accumulation (no Int64 boxing per digit);
       past max_int headroom, finish in Int64 modulo 2^64 *)
    let v = parse_hex_go src hi (i + 2) 0 in
    if neg then Int64.neg v else v
  end else begin
    let v = parse_dec_go src hi i 0 in
    if neg then Int64.neg v else v
  end

let parse_imm_slice src lo hi : int64 =
  if lo >= hi then raise Bail
  else if String.unsafe_get src lo = '-' then parse_imm_body src hi (lo + 1) true
  else if String.unsafe_get src lo = '+' then parse_imm_body src hi (lo + 1) false
  else parse_imm_body src hi lo false

(* Native-int immediate (AR encode): immediates/displacements on
   the hot path are small, and the int64 form boxed twice per
   occurrence (parse result + disp accumulation) only to be
   discarded by the imm/mem caches.  Magnitude is capped well
   inside int range; anything larger bails to the generic
   parser, whose int64 modulo-2^64 result is exact, so
   acceptance and values are unchanged. *)
let imm_int_cap = 1 lsl 40

let rec parse_dec_int_go src hi k acc =
  if k >= hi then acc
  else begin
    let c = String.unsafe_get src k in
    if c < '0' || c > '9' then raise Bail
    else if acc > imm_int_cap / 10 then raise Bail
    else parse_dec_int_go src hi (k + 1) (acc * 10 + Char.code c - 48)
  end

let rec parse_hex_int_go src hi k acc =
  if k >= hi then acc
  else begin
    let c = String.unsafe_get src k in
    let d =
      if c >= '0' && c <= '9' then Char.code c - 48
      else if c >= 'a' && c <= 'f' then Char.code c - 87
      else if c >= 'A' && c <= 'F' then Char.code c - 55
      else -1
    in
    if d < 0 then raise Bail
    else if acc > imm_int_cap / 16 then raise Bail
    else parse_hex_int_go src hi (k + 1) (acc * 16 + d)
  end

let parse_imm_slice_int src lo hi : int =
  if lo >= hi then raise Bail;
  let (neg, i) =
    if String.unsafe_get src lo = '-' then (true, lo + 1)
    else if String.unsafe_get src lo = '+' then (false, lo + 1)
    else (false, lo)
  in
  if i >= hi then raise Bail;
  let v =
    if i + 1 < hi && String.unsafe_get src i = '0'
       && (String.unsafe_get src (i + 1) = 'x' || String.unsafe_get src (i + 1) = 'X') then begin
      if hi - (i + 2) = 0 then raise Bail;
      parse_hex_int_go src hi (i + 2) 0
    end else parse_dec_int_go src hi i 0
  in
  if neg then -v else v

let rec scan_ident src i hi =
  if i < hi && is_ident (String.unsafe_get src i) then scan_ident src (i + 1) hi else i

let rec scan_digits src i hi =
  if i < hi && String.unsafe_get src i >= '0' && String.unsafe_get src i <= '9'
  then scan_digits src (i + 1) hi else i

(* cold15: mem-term scans fused with their consumers.  The ident
   scan packs bytes as it goes (packed form identical to
   pack_slice, 0 outside length 2..6) so the rip test and
   hot_reg need no reread; the digit scan accumulates the value
   with parse_dec_int_go's exact cap/Bail behaviour, so a
   displacement is read once instead of scan_digits +
   parse_imm_slice_int rescanning it. *)
let rec scan_ident_pack src hi i shift acc =
  if i < hi then
    let c = String.unsafe_get src i in
    if is_ident c then
      scan_ident_pack src hi (i + 1) (shift + 8)
        (if shift < 48 then acc lor (Char.code c lsl shift) else acc)
    else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)
  else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)

let rec scan_digits_value src hi i acc =
  if i < hi then
    let c = String.unsafe_get src i in
    if c >= '0' && c <= '9' then begin
      if acc > imm_int_cap / 10 then raise Bail;
      scan_digits_value src hi (i + 1) (acc * 10 + Char.code c - 48)
    end else (i, acc)
  else (i, acc)

let rec skip_sp_slice src hi i =
  if i < hi && (String.unsafe_get src i = ' ' || String.unsafe_get src i = '\t')
  then skip_sp_slice src hi (i + 1) else i

let rec scale_value_go src de k acc =
  if k >= de then acc
  else scale_value_go src de (k + 1) (acc * 10 + Char.code (String.unsafe_get src k) - 48)

let rec parse_mem_terms src hi width i sign first base index disp
    rip_label label =
  if i >= hi then begin
    (match rip_label with Some "" -> raise Bail | _ -> ());
    mem_operand width base index (Int64.of_int disp) rip_label label
  end else begin
    let (i, sign) =
      if first then (i, sign)
      else begin
        let i = skip_sp_slice src hi i in
        if i >= hi then raise Bail;
        match String.unsafe_get src i with
        | '+' -> (skip_sp_slice src hi (i + 1), 1)
        | '-' -> (skip_sp_slice src hi (i + 1), -1)
        | _ -> raise Bail
      end
    in
    if i >= hi then raise Bail;
    if is_ident_start src.[i] then begin
      let (name_hi, name_packed) = scan_ident_pack src hi i 0 0 in
      let j = skip_sp_slice src hi name_hi in
      let (scale, j) =
        if j < hi && src.[j] = '*' then begin
          let ds = skip_sp_slice src hi (j + 1) in
          let de = scan_digits src ds hi in
          if ds = de then raise Bail;
          (scale_value_go src de ds 0, de)
        end else (1, j)
      in
      if name_packed = 844424937498994 (* rip *) then begin
        if scale <> 1 || sign <> 1 then raise Bail;
        parse_mem_terms src hi width j sign false base index disp
          (Some "") label
      end else
        let r =
          let hot = hot_reg_packed name_packed in
          if hot != no_reg then hot
          else slice_table_find no_reg reg_slice_table src i name_hi
        in
        if r != no_reg then begin
            if scale = 1 && sign = 1 && base = None then
              parse_mem_terms src hi width j sign false (Some r) index
                disp rip_label label
            else if index = None && sign = 1
                    && (scale = 1 || scale = 2 || scale = 4 || scale = 8)
            then
              parse_mem_terms src hi width j sign false base
                (Some (r, scale)) disp rip_label label
            else raise Bail
        end else begin
            if scale <> 1 then raise Bail;
            if sign <> 1 then raise Bail;
            let name = String.sub src i (name_hi - i) in
            if rip_label = Some "" then
              parse_mem_terms src hi width j sign false base index disp
                (Some name) label
            else if label = None then
              parse_mem_terms src hi width j sign false base index disp
                rip_label (Some name)
            else raise Bail
        end
    end else begin
      let (de, v) = scan_digits_value src hi i 0 in
      if de = i then raise Bail;
      let disp = if sign = 1 then disp + v else disp - v in
      if disp > imm_int_cap || disp < -imm_int_cap then raise Bail;
      parse_mem_terms src hi width de sign false base index
        disp rip_label label
    end
  end

let parse_mem_slice src lo hi width : operand =
  (* inner slice (brackets stripped by caller), same term grammar
     and acceptance as parse_mem; any deviation raises Bail *)
  let i = skip_sp_slice src hi lo in
  if i < hi && src.[i] = '-' then
    parse_mem_terms src hi width (skip_sp_slice src hi (i + 1)) (-1) true
      None None 0 None None
  else
    parse_mem_terms src hi width i 1 true None None 0 None None

let starts_with_slice src lo hi p =
  let n = String.length p in
  hi - lo >= n && slice_eq src lo (lo + n) p

let parse_operand_slice src lo0 hi0 : operand =
  let lo = skip_ws_fwd src lo0 hi0 in
  let hi = skip_ws_bwd src lo hi0 in
  if lo >= hi then raise Bail;
  (* cold16: first-char dispatch for the operand classes that
     are disjoint from every later test.  '[' cannot carry a
     width prefix (those are letter-led) and lo is already
     ws-trimmed, so the width match + skip_ws_fwd + st check
     were pure overhead per mem operand.  Digit/sign-led
     slices cannot be width/reg/label forms (all ident-led),
     so they go straight to the immediate parse instead of
     pack_slice + slice-table hash miss first.  '.'/'_'/'$'-led
     slices cannot be registers (letter-led) or width forms,
     so they skip the hot pack and the slice-table hash scan
     over the whole label name; a non-ident tail Bails exactly
     where the old label-then-imm fallthrough Bailed.  Every
     other first char takes the original path unchanged. *)
  match src.[lo] with
  | '[' ->
      if hi - lo < 2 || src.[hi - 1] <> ']' then raise Bail;
      parse_mem_slice src (lo + 1) (hi - 1) 0
  | '0' .. '9' | '-' | '+' ->
      imm_operand_int (parse_imm_slice_int src lo hi)
  | '.' | '_' | '$' ->
      if scan_ident src lo hi = hi then Label (String.sub src lo (hi - lo))
      else raise Bail
  | _ ->
  let width, rlo =
    match src.[lo] with
    | 'b' when starts_with_slice src lo hi "byte ptr " -> (8, lo + 9)
    | 'w' when starts_with_slice src lo hi "word ptr " -> (16, lo + 9)
    | 'd' when starts_with_slice src lo hi "dword ptr " -> (32, lo + 10)
    | 'q' when starts_with_slice src lo hi "qword ptr " -> (64, lo + 10)
    | _ -> (0, lo)
  in
  let rlo = skip_ws_fwd src rlo hi in
  if rlo < hi && src.[rlo] = '[' then begin
    if hi - rlo < 2 || src.[hi - 1] <> ']' then raise Bail;
    parse_mem_slice src (rlo + 1) (hi - 1) width
  end else if width <> 0 then raise Bail
  else if hi - lo = 5 && src.[lo] = 's' && src.[lo + 1] = 't'
          && src.[lo + 2] = '(' && src.[lo + 3] >= '0'
          && src.[lo + 3] <= '7' && src.[lo + 4] = ')' then
    st_operands.(Char.code src.[lo + 3] - Char.code '0')
  else
    let op =
      let hot = hot_reg_operand src lo hi in
      if hot != no_operand then hot
      else slice_table_find no_operand reg_operand_slice_table src lo hi
    in
    if op != no_operand then op
    else if is_ident_start src.[lo] && scan_ident src lo hi = hi
    then Label (String.sub src lo (hi - lo))
    else imm_operand_int (parse_imm_slice_int src lo hi)

(* Callback form: emit only after the whole line parses, so a
   Bail leaves zero side effects for the slow-path reparse.
   No separate # / quote prescan: a # or quote in the mnemonic
   zone misses the mnemonic table, in the operand zone the
   split loop bails, and label names cannot contain either. *)
(* single-cons forward lists; Bail past 8 labels/ops so
   recursion depth stays bounded and the slow path (which
   is iterative) takes pathological lines *)
(* Two-pass labels: pass one only scans (no tuple/cons/substring
   per line, the common no-label line allocates nothing here);
   pass two emits after the whole line parses, preserving the
   zero-side-effect Bail contract.  Bail past 8 labels so the
   slow path takes pathological lines. *)
let rec fast_labels_end src hi r n =
  if n > 8 then raise Bail
  else if r < hi && is_ident_start src.[r] then begin
    let i = scan_ident src r hi in
    if i < hi && src.[i] = ':' then
      fast_labels_end src hi (skip_ws_fwd src (i + 1) hi) (n + 1)
    else r
  end else r

let rec fast_labels_emit emit src hi r =
  if r < hi && is_ident_start src.[r] then begin
    let i = scan_ident src r hi in
    if i < hi && src.[i] = ':' then begin
      emit (Label_def (String.sub src r (i - r)));
      fast_labels_emit emit src hi (skip_ws_fwd src (i + 1) hi)
    end
  end

let rec scan_word_go src hi i =
  if i < hi && src.[i] <> ' ' && src.[i] <> '\t'
  then scan_word_go src hi (i + 1) else i

(* cold11: pack mnemonic bytes while scanning the word, so
   hot_mnem need not reread them via pack_slice.  Packed form
   identical to pack_slice; words longer than 6 pack to 0. *)
let rec scan_word_pack src hi i shift acc =
  if i < hi then
    let c = String.unsafe_get src i in
    if c <> ' ' && c <> '\t' then
      scan_word_pack src hi (i + 1) (shift + 8)
        (if shift < 48 then acc lor (Char.code c lsl shift) else acc)
    else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)
  else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)

(* cold13: first-word ident scan fused with mnemonic pack.
   Caller guarantees ident_start at entry; stops at first
   non-ident char.  Packed form identical to scan_word_pack. *)
let rec scan_first_pack src hi i shift acc =
  if i < hi then
    let c = String.unsafe_get src i in
    if is_ident c then
      scan_first_pack src hi (i + 1) (shift + 8)
        (if shift < 48 then acc lor (Char.code c lsl shift) else acc)
    else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)
  else (i, if shift <= 48 && shift >= 16 then acc lor ((shift / 8) lsl 48) else 0)

(* cold14: pack the current operand segment while split-scanning
   it (leading ws not packed, mirroring parse_operand_slice's
   trim; any trailing/internal ws or length > 6 makes the pack
   miss every hot register).  A packed hot-register hit is
   exactly what parse_operand_slice would return for that
   segment, so it skips the rescan (trim + width dispatch +
   pack_slice reread); every other segment falls through to
   parse_operand_slice unchanged.  # / quote still Bail during
   the scan, before any packed hit is consumed. *)
let packed_operand src start k shift acc =
  if shift >= 16 && shift <= 48 then begin
    let op = hot_reg_operand_packed (acc lor ((shift / 8) lsl 48)) in
    if op != no_operand then op else parse_operand_slice src start k
  end else parse_operand_slice src start k

let rec split_ops_slice src hi start k depth n shift acc =
  if n > 8 then raise Bail
  else if k >= hi then [packed_operand src start hi shift acc]
  else
    let c = String.unsafe_get src k in
    match c with
    | '#' | '"' -> raise Bail
    | ',' when depth = 0 ->
        let op = packed_operand src start k shift acc in
        op :: split_ops_slice src hi (k + 1) (k + 1) depth (n + 1) 0 0
    | (' ' | '\t' | '\r') when shift = 0 ->
        split_ops_slice src hi start (k + 1) depth n shift acc
    | '[' ->
        split_ops_slice src hi start (k + 1) (depth + 1) n
          (shift + 8)
          (if shift < 48 then acc lor (Char.code c lsl shift) else acc)
    | ']' ->
        split_ops_slice src hi start (k + 1) (depth - 1) n
          (shift + 8)
          (if shift < 48 then acc lor (Char.code c lsl shift) else acc)
    | _ ->
        split_ops_slice src hi start (k + 1) depth n
          (shift + 8)
          (if shift < 48 then acc lor (Char.code c lsl shift) else acc)

let fast_parse_line emit src lo0 hi0 line : bool =
  try
    let lo = skip_ws_fwd src lo0 hi0 in
    let hi = skip_ws_bwd src lo hi0 in
    if lo >= hi then true
    else begin
      let fallback () =
        let r = fast_labels_end src hi lo 0 in
        if r >= hi then (r, r, 0)
        else let (i, p) = scan_word_pack src hi r 0 0 in (r, i, p)
      in
      let (r, i, packed) =
        if is_ident_start src.[lo] then begin
          let (i0, p0) = scan_first_pack src hi lo 0 0 in
          if i0 >= hi || src.[i0] = ' ' || src.[i0] = '\t' then (lo, i0, p0)
          else if src.[i0] = ':' then begin
            let r = fast_labels_end src hi (skip_ws_fwd src (i0 + 1) hi) 1 in
            if r >= hi then (r, r, 0)
            else let (i, p) = scan_word_pack src hi r 0 0 in (r, i, p)
          end
          else fallback ()
        end
        else fallback ()
      in
      if r >= hi then begin
        fast_labels_emit emit src hi lo; true
      end
      else if src.[r] = '.' then raise Bail
      else begin
        let mnem =
          let hot = hot_mnem_packed packed in
          if hot <> "" then hot
          else slice_table_find "" mnem_slice_table src r i
        in
        if mnem = "" then raise Bail;
        let olo = skip_ws_fwd src i hi in
        let ops =
          if olo >= hi then []
          else split_ops_slice src hi olo olo 0 0 0 0
        in
        if r > lo then fast_labels_emit emit src hi lo;
        emit (Inst { mnem; prefix = None; ops; line });
        true
      end
    end
  with Bail -> false


(* .equ NAME, imm (whole-program units only: SA_HEAP_BYTES):
   expand equ names to their numeric value, evaluating a
   trailing +/- imm, and blank the definition line (line
   numbers preserved).  Tokens inside quotes or after a '#'
   comment are data, never substituted.  Any .equ form outside
   this shape, or a redefinition with a different value,
   leaves the text untouched so the generic parser falls back
   to as exactly as before.  Runs only when ".equ" occurs, so
   object units pay one substring scan. *)
let expand_equ src =
  let n = String.length src in
  let rec has_equ i =
    match String.index_from_opt src i '.' with
    | None -> false
    | Some i ->
        (i + 4 <= n && String.sub src i 4 = ".equ") || has_equ (i + 1)
  in
  if not (has_equ 0) then src
  else begin
  let n = n in
  (* collect definitions first: lines whose trimmed form starts
     with .equ ; record their byte ranges to blank *)
  let defs : (string, int64) Hashtbl.t = Hashtbl.create 4 in
  let def_ranges = ref [] in
  let bad = ref false in
  let rec scan_lines i =
    if i < n then begin
      let stop =
        match String.index_from_opt src i '\n' with
        | Some j -> j | None -> n
      in
      let j = ref i in
      while !j < stop && (src.[!j] = ' ' || src.[!j] = '\t') do incr j done;
      if !j + 4 <= stop && String.sub src !j 4 = ".equ" then begin
        let rest = trim (String.sub src (!j + 4) (stop - !j - 4)) in
        (match split_ops rest with
         | [ name; v ] when is_label name ->
             (match parse_imm v with
              | Some value ->
                  (match Hashtbl.find_opt defs name with
                   | Some old when old <> value -> bad := true
                   | _ -> Hashtbl.replace defs name value)
              | None -> bad := true)
         | _ -> bad := true);
        def_ranges := (i, stop) :: !def_ranges
      end;
      scan_lines (stop + 1)
    end
  in
  scan_lines 0;
  if !bad || Hashtbl.length defs = 0 then src
  else begin
    (* single pass: copy verbatim chunks, substitute equ tokens
       outside quotes/comments, blank definition ranges *)
    let ranges = Array.of_list (List.rev !def_ranges) in
    let nr = Array.length ranges in
    let b = Buffer.create (n + 64) in
    let i = ref 0 and chunk = ref 0 and ri = ref 0 in
    let flush upto =
      if upto > !chunk then
        Buffer.add_substring b src !chunk (upto - !chunk)
    in
    while !i < n do
      if !ri < nr && !i = fst ranges.(!ri) then begin
        flush !i;
        i := snd ranges.(!ri);
        chunk := !i;
        incr ri
      end else begin
        let c = src.[!i] in
        if c = '"' then begin
          (* skip quoted span verbatim *)
          incr i;
          while !i < n && src.[!i] <> '"' && src.[!i] <> '\n' do
            if src.[!i] = '\\' then i := !i + 2 else incr i
          done;
          if !i < n && src.[!i] = '"' then incr i
        end else if c = '#' then begin
          while !i < n && src.[!i] <> '\n' do incr i done
        end else if is_ident_start c then begin
          let j = ref !i in
          while !j < n && is_ident src.[!j] do incr j done;
          (match Hashtbl.find_opt defs (String.sub src !i (!j - !i)) with
           | None -> i := !j
           | Some value ->
               flush !i;
               let k = ref !j in
               let value =
                 if !k < n
                    && (src.[!k] = '+' || src.[!k] = '-'
                        || src.[!k] = '*' || src.[!k] = '/')
                 then begin
                   let op = src.[!k] in
                   let d0 = !k + 1 in
                   let d = ref d0 in
                   while !d < n && src.[!d] >= '0' && src.[!d] <= '9'
                   do incr d done;
                   if !d > d0 then begin
                     let rhs =
                       Int64.of_string (String.sub src d0 (!d - d0))
                     in
                     if op = '/' && rhs = 0L then value
                     else begin
                       k := !d;
                       match op with
                       | '+' -> Int64.add value rhs
                       | '-' -> Int64.sub value rhs
                       | '*' -> Int64.mul value rhs
                       | _ -> Int64.div value rhs
                     end
                   end else value
                 end else value
               in
               Buffer.add_string b (Int64.to_string value);
               i := !k;
               chunk := !i)
        end else incr i
      end
    done;
    flush n;
    Buffer.contents b
  end
  end

(* Streaming fold over a whole .s text: linear, no AST retained.
   Returns Error fallback for the first out-of-subset line. *)
let parse_fold f init src =
  let src = expand_equ src in
  let n = String.length src in
  let acc = ref init in
  (* one emit closure for the whole text, line_no/start as loop
     parameters: no per-line closure or ref traffic *)
  let emit item = acc := f !acc item in
  try
    let rec loop line_no start =
      if start > n then Ok !acc
      else begin
        let stop =
          match String.index_from_opt src start '\n' with
          | Some i -> i
          | None -> n
        in
        let line_no = line_no + 1 in
        if not (fast_parse_line emit src start stop line_no) then
          List.iter emit
            (parse_line ~line:line_no
               (String.sub src start (stop - start)));
        loop line_no (if stop = n then n + 1 else stop + 1)
      end
    in
    loop 0 0
  with Fallback fb -> Error fb

(* Collecting parse for the encoder (U2). *)
let parse src =
  match parse_fold (fun acc item -> item :: acc) [] src with
  | Ok items -> Ok (List.rev items)
  | Error fb -> Error fb

(* ---- shape statistics ---- *)

type stats = {
  st_lines : int;
  st_insts : int;
  st_shapes : (string, int) Hashtbl.t;
}

let shape_stats src =
  let shapes = Hashtbl.create 256 in
  let insts = ref 0 in
  let count_lines =
    let c = ref 0 in
    String.iter (fun ch -> if ch = '\n' then incr c) src;
    !c
  in
  match
    parse_fold
      (fun () item ->
         match item with
         | Inst { mnem; prefix; ops; _ } ->
             incr insts;
             let k = shape_of_inst mnem prefix ops in
             let prev = match Hashtbl.find_opt shapes k with
               | Some v -> v | None -> 0 in
             Hashtbl.replace shapes k (prev + 1)
         | Label_def _ | Directive _ -> ())
      () src
  with
  | Ok () -> Ok { st_lines = count_lines; st_insts = !insts; st_shapes = shapes }
  | Error fb -> Error fb
