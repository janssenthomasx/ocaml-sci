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

type reg = { rname : string; rwidth : int (* bits; 128 = xmm *) }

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
    List.iter (fun n -> Hashtbl.replace t n { rname = n; rwidth = width }) names
  in
  add 64 [ "rax"; "rcx"; "rdx"; "rbx"; "rsp"; "rbp"; "rsi"; "rdi";
           "r8"; "r9"; "r10"; "r11"; "r12"; "r13"; "r14"; "r15" ];
  add 32 [ "eax"; "ecx"; "edx"; "ebx"; "esp"; "ebp"; "esi"; "edi";
           "r8d"; "r9d"; "r10d"; "r11d"; "r12d"; "r13d"; "r14d"; "r15d" ];
  add 16 [ "ax"; "cx"; "dx"; "bx"; "sp"; "bp"; "si"; "di";
           "r8w"; "r9w"; "r10w"; "r11w"; "r12w"; "r13w"; "r14w"; "r15w" ];
  add 8 [ "al"; "cl"; "dl"; "bl"; "spl"; "bpl"; "sil"; "dil";
          "r8b"; "r9b"; "r10b"; "r11b"; "r12b"; "r13b"; "r14b"; "r15b" ];
  add 128 [ "xmm0"; "xmm1"; "xmm2"; "xmm3"; "xmm4"; "xmm5"; "xmm6"; "xmm7";
           "xmm8"; "xmm9"; "xmm10"; "xmm11"; "xmm12"; "xmm13"; "xmm14"; "xmm15" ];
  t

let find_reg s = Hashtbl.find_opt reg_table s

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
  Mem { mwidth = width; mbase = !base; mindex = !index; mdisp = !disp;
        mrip_label = !rip_label; mlabel = !label }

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
    Reg { rname = "st" ^ String.make 1 s.[3]; rwidth = 80 }
  else
    match find_reg s with
    | Some r -> Reg r
    | None ->
        (match parse_imm s with
         | Some v -> Imm v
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
      else if e >= '0' && e <= '7' then begin
        if !i + 3 >= n then fallback line text "bad octal escape in .ascii";
        let v = (Char.code e - 48) * 64
              + (Char.code s.[!i + 2] - 48) * 8
              + (Char.code s.[!i + 3] - 48) in
        Buffer.add_char b (Char.chr (v land 0xff));
        i := !i + 4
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
      if sec <> "" && sec.[0] = '.'
         && String.for_all (fun c -> is_ident c || c = '-') sec
      then D_section sec
      else fallback line text "bad .section"
  | ".globl" ->
      if is_label arg then D_globl arg else fallback line text "bad .globl"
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
      (match parse_imm arg with
       | Some v -> D_byte (Int64.to_int v land 0xff)
       | None -> fallback line text "bad .byte")
  | ".quad" ->
      (match parse_imm arg with
       | Some v -> D_quad_imm v
       | None ->
           if is_label arg then D_quad_label arg
           else fallback line text "bad .quad")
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
  | ".zero" | ".space" ->
      (match parse_imm arg with
       | Some v when v >= 0L && v <= 16777216L -> D_zero (Int64.to_int v)
       | _ -> fallback line text "bad .zero")
  | ".align" ->
      (match parse_imm arg with
       | Some v when v >= 1L && v <= 65536L -> D_align (Int64.to_int v)
       | _ -> fallback line text "bad .align")
  | ".fill" ->
      (match split_ops arg with
       | [ a; b; c ] ->
           (match (parse_imm a, parse_imm b, parse_imm c) with
            | Some x, Some y, Some z ->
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

(* Streaming fold over a whole .s text: linear, no AST retained.
   Returns Error fallback for the first out-of-subset line. *)
let parse_fold f init src =
  let n = String.length src in
  let acc = ref init in
  let line_no = ref 0 in
  let start = ref 0 in
  try
    while !start <= n do
      let stop =
        match String.index_from_opt src !start '\n' with
        | Some i -> i
        | None -> n
      in
      incr line_no;
      let raw = String.sub src !start (stop - !start) in
      List.iter (fun item -> acc := f !acc item)
        (parse_line ~line:!line_no raw);
      if stop = n then start := n + 1 else start := stop + 1
    done;
    Ok !acc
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
