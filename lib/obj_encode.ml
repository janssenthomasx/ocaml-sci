(* Direct .o emission, U2: x86-64 encoder + ELF64 relocatable
   writer for the Obj_parse item ADT (docs/OBJECT_MODE.md route (a)).

   One walk at fixed length (branches rel32, rip-relative always
   disp32, immediates sized by value semantics), so label offsets
   are known as soon as they are defined; forward branch targets
   are patched after the walk.  Before ELF layout, a relaxation
   pass compacts .text: jmp to a .L label and jcc to a same-section
   label shrink to rel8 when in range (call and named jmp keep
   PLT32), alignment padding is recomputed, and label/reloc/fixup
   offsets are remapped.  SA_NO_REL8=1 disables relaxation.  Relocations mirror GNU as on the object-mode
   surface: R_X86_64_PLT32 for call/jmp to a named label (defined
   or not), R_X86_64_PC32 for rip-relative operands (section
   symbol + label offset - 4 for local labels, symbol - 4 for
   global/undefined), R_X86_64_64 for .quad label, R_X86_64_32S
   for absolute [label] memory.  .L* labels resolve internally
   and never enter the symbol table, as with as.

   Contract: any shape outside the encoder's table raises the
   internal fallback and [encode] returns [Error why] for the
   whole unit; it never partially succeeds and never raises. *)

open Obj_parse

exception Enc_fallback of string

let fail fmt = Printf.ksprintf (fun s -> raise (Enc_fallback s)) fmt

(* ---------- registers ---------- *)

(* architectural index rides in the reg record (obj_parse builds
   each width table in index order); no per-operand hash lookup *)
let reg_index (r : reg) : int = r.rindex

let is_xmm (r : reg) = r.rwidth = 128

(* byte registers spl/bpl/sil/dil and r8b..r15b need a REX byte *)
let is_high_byte (r : reg) =
  r.rwidth = 8
  && (r.rname = "ah" || r.rname = "ch" || r.rname = "dh" || r.rname = "bh")

let reg_needs_rex (r : reg) =
  r.rwidth = 8 && reg_index r >= 4 && not (is_high_byte r)

(* ---------- immediates ---------- *)

let fits_i8 v = v >= -128L && v <= 127L
let fits_i32 v = v >= -2147483648L && v <= 2147483647L
let fits_u32 v = v >= 0L && v <= 4294967295L

(* packed byte sequence in one int: bytes LE in low 32 bits,
   length in bits 32+; no cons per prefix/opcode byte *)
let pack1 b = b lor (1 lsl 32)
let pack2 a b = a lor (b lsl 8) lor (2 lsl 32)
let pack3 a b c = a lor (b lsl 8) lor (c lsl 16) lor (3 lsl 32)
let append_packed p q =
  (p land 0xffffffff)
  lor ((q land 0xffffffff) lsl (8 * (p lsr 32)))
  lor (((p lsr 32) + (q lsr 32)) lsl 32)
let ( +@ ) = append_packed

(* Section storage (AR encode): own growable Bytes + length,
   written in place.  Buffer.add_subbytes per instruction paid
   a call + resize check + record-field traffic to copy ~5
   bytes from scratch; here emit paths ensure capacity with an
   inline compare and blit/write straight at slen.  sbytes is
   uninitialised past slen; only [0, slen) is ever read. *)
type section = {
  sname : string;
  mutable sbytes : Bytes.t;
  mutable slen : int;
  mutable salign : int; (* bytes *)
  mutable spresent : bool;
}

let sec_ensure sec extra =
  let cap = Bytes.length sec.sbytes in
  if sec.slen + extra > cap then begin
    let new_cap = max (cap * 2) (sec.slen + extra) in
    let nb = Bytes.create new_cap in
    Bytes.blit sec.sbytes 0 nb 0 sec.slen;
    sec.sbytes <- nb
  end

let sec_add_string sec str =
  let n = String.length str in
  sec_ensure sec n;
  Bytes.blit_string str 0 sec.sbytes sec.slen n;
  sec.slen <- sec.slen + n

let sec_add_subbytes sec b off n =
  sec_ensure sec n;
  Bytes.blit b off sec.sbytes sec.slen n;
  sec.slen <- sec.slen + n

let sec_add_char sec c =
  sec_ensure sec 1;
  Bytes.unsafe_set sec.sbytes sec.slen c;
  sec.slen <- sec.slen + 1

(* direct little-endian writes at slen, no intermediate list *)
let add_imm sec n v =
  if n <= 0 then () else begin
  sec_ensure sec n;
  let off = sec.slen in
  (match n with
   | 1 -> Bytes.set_int8 sec.sbytes off (Int64.to_int v)
   | 2 -> Bytes.set_int16_le sec.sbytes off (Int64.to_int v)
   | 4 -> Bytes.set_int32_le sec.sbytes off (Int64.to_int32 v)
   | 8 -> Bytes.set_int64_le sec.sbytes off v
   | _ ->
       for i = 0 to n - 1 do
         Bytes.set sec.sbytes (off + i)
           (Char.chr
              (Int64.to_int
                 (Int64.logand (Int64.shift_right_logical v (8 * i))
                    0xffL)))
       done);
  sec.slen <- off + n
  end

(* fill writes: Bytes.fill (memset) instead of chunk copies;
   n <= 0 writes nothing, as before *)
let add_fill_char sec fill n =
  if n > 0 then begin
    sec_ensure sec n;
    Bytes.fill sec.sbytes sec.slen n fill;
    sec.slen <- sec.slen + n
  end

let add_fill_pattern sec count size value =
  if count > 0 then begin
    sec_ensure sec (count * size);
    let v = Int64.of_int value in
    let base = sec.slen in
    for r = 0 to count - 1 do
      for i = 0 to size - 1 do
        Bytes.unsafe_set sec.sbytes (base + r * size + i)
          (Char.chr
             (Int64.to_int
                (Int64.logand (Int64.shift_right_logical v (8 * i))
                   0xffL)))
      done
    done;
    sec.slen <- base + count * size
  end

let check_imm_width width v =
  (* value must be representable at [width] bits, signed or unsigned *)
  let ok =
    match width with
    | 8 -> v >= -128L && v <= 255L
    | 16 -> v >= -32768L && v <= 65535L
    | 32 -> fits_i32 v || fits_u32 v
    | 64 -> true
    | _ -> false
  in
  if not ok then fail "immediate %Ld does not fit %d bits" v width

(* imm field of the 81/f7/69 forms is at most 32 bits; at width 64
   it is sign-extended, so a value outside i32 would silently
   truncate or sign-flip (add rax, 2147483648 -> -2147483648).
   as rejects that shape; fall back instead of misencoding.
   Widths <= 32 keep check_imm_width semantics (u32 truncation
   is the architectural meaning there). *)
let check_imm_sext width v =
  if width = 64 && not (fits_i32 v) then
    fail "immediate %Ld does not fit sign-extended 32 bits" v;
  check_imm_width width v

(* ---------- state ---------- *)

(* relocation against a label name; resolved to a symbol or a
   section symbol + addend once globals/definitions are known *)
type reloc = {
  rsec : string;
  mutable roff : int; (* remapped by rel8 relaxation *)
  rtype : int;
  rlabel : string;
  radd : int64;
}

type fixup = {
  fsec : string;
  mutable foff : int; (* offset of the rel field, remapped by relaxation *)
  mutable fstart : int; (* instruction start offset *)
  fkind : int; (* 0 = call, 1 = jmp, 2+cc = jcc *)
  mutable fshort : bool; (* relaxed to rel8 *)
  flabel : string;
  fplt : bool; (* call/jmp: PLT32 unless .L-internal *)
}

(* alignment directive in a section: pad occupies
   [astart, astart+apad), aligned point is astart+apad;
   aseq orders it against label definitions at the same offset *)
type align_rec = {
  asec : string;
  astart : int;
  apad : int;
  aalign : int;
  aseq : int;
}

type state = {
  sections : (string, section) Hashtbl.t;
  mutable sec_order : string list; (* creation order, reversed *)
  mutable cur : string;
  mutable cur_sec : section option; (* cache of sections[cur] *)
  mutable cur_no_inst : bool;
    (* cur is .bss/.note.GNU-stack: cached so encode_inst does
       not string-compare the section name per instruction *)
  text_hint : int;
    (* .text buffer presize from source length (0 = default):
       a corpus unit's .text is ~src/4, and Buffer doubling
       from 16KiB otherwise copies/allocates ~2x the final
       section in the major heap per unit *)
  labels : (string, string * int) Hashtbl.t;
  mutable label_order : string list;
  globals : (string, unit) Hashtbl.t;
  weaks : (string, unit) Hashtbl.t;
  types : (string, string) Hashtbl.t;
  aliases : (string, string) Hashtbl.t;
  mutable alias_order : string list;
  mutable relocs : reloc list;
  mutable fixups : fixup list;
  mutable aligns : align_rec list;
  label_seq : (string, int) Hashtbl.t;
  mutable seq : int;
  referenced : (string, unit) Hashtbl.t;
  mutable ref_order : string list;
  mutable reject_bucket : string option;
    (* set by encode_item for instruction rejects: encode/<shape> *)
  (* whole-instruction scratch: rm_plan_into writes modrm/sib/disp
     at rm_head, emit_rm back-fills legacy/REX/opcode into the head
     room and appends the immediate, then copies the whole
     instruction into the section buffer with one add_subbytes;
     no per-instruction string/record allocation and no per-byte
     Buffer calls.  Not reentrant: emit_rm/emit_packed are the only
     consumers, each consumes immediately and never recurses. *)
  rm_scratch : Bytes.t;
  mutable rm_len : int;
  mutable rm_rex_b : bool;
  mutable rm_rex_x : bool;
  mutable rm_force_rex : bool;
  (* pending r/m relocation, flattened scalars: off < 0 = none;
     avoids an option+tuple allocation per rip/label mem operand *)
  mutable rm_reloc_off : int;
  mutable rm_reloc_ty : int;
  mutable rm_reloc_label : string;
  mutable rm_reloc_add : int64;
}

let section_props = function
  | ".text" -> (1, 0x6) (* PROGBITS, AX *)
  | ".rodata" -> (1, 0x2) (* PROGBITS, A *)
  | ".data" -> (1, 0x3) (* PROGBITS, WA *)
  | ".bss" -> (8, 0x3) (* NOBITS, WA *)
  | ".data.rel.ro" -> (1, 0x3)
  | ".note.GNU-stack" -> (1, 0x0)
  | other -> fail "unsupported section %s" other

let get_section st name =
  match Hashtbl.find_opt st.sections name with
  | Some s -> s
  | None ->
      ignore (section_props name);
      let cap =
        if name = ".text" && st.text_hint > 1024 then st.text_hint
        else 1024
      in
      let s = { sname = name; sbytes = Bytes.create cap; slen = 0;
                salign = 1; spresent = false } in
      Hashtbl.replace st.sections name s;
      st.sec_order <- name :: st.sec_order;
      s

let cur_section st =
  match st.cur_sec with
  | Some s -> s
  | None ->
      let s = get_section st st.cur in
      st.cur_sec <- Some s;
      s

(* Single-hash insert-if-absent: length growth tells whether
   the key was new, so no mem+replace double hash per call.
   Replacing an existing () with () is unobservable. *)
let reference st name =
  if not (Hashtbl.mem st.referenced name) then begin
    Hashtbl.replace st.referenced name ();
    st.ref_order <- name :: st.ref_order
  end

let is_local_label name =
  String.length name >= 2 && name.[0] = '.' && name.[1] = 'L'

(* ---------- r/m operand plan (scratch, direct write) ---------- *)

let scale_bits = function
  | 1 -> 0 | 2 -> 1 | 4 -> 2 | 8 -> 3
  | s -> fail "bad scale %d" s

(* scratch writers: return the offset just past the last byte.
   Unrolled for the lengths every call site produces (packed
   0..4, imm 0/1/2/4/8); the generic loop stays for any other
   length.  unsafe_set is sound here: scr is the 32-byte
   rm_scratch and off+n is bounded by construction at every
   call site (prefix <= rm_head, plan <= 6, imm <= 8). *)
let scratch_put_packed scr off p =
  let n = p lsr 32 in
  (match n with
   | 0 -> ()
   | 1 -> Bytes.unsafe_set scr off (Char.unsafe_chr (p land 0xff))
   | 2 ->
       Bytes.unsafe_set scr off (Char.unsafe_chr (p land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((p lsr 8) land 0xff))
   | 3 ->
       Bytes.unsafe_set scr off (Char.unsafe_chr (p land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((p lsr 8) land 0xff));
       Bytes.unsafe_set scr (off + 2)
         (Char.unsafe_chr ((p lsr 16) land 0xff))
   | 4 ->
       Bytes.unsafe_set scr off (Char.unsafe_chr (p land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((p lsr 8) land 0xff));
       Bytes.unsafe_set scr (off + 2)
         (Char.unsafe_chr ((p lsr 16) land 0xff));
       Bytes.unsafe_set scr (off + 3)
         (Char.unsafe_chr ((p lsr 24) land 0xff))
   | _ ->
       for i = 0 to n - 1 do
         Bytes.set scr (off + i) (Char.chr ((p lsr (8 * i)) land 0xff))
       done);
  off + n

let scratch_put_imm scr off n v =
  let lo = Int64.to_int v in
  (match n with
   | 0 -> ()
   | 1 -> Bytes.unsafe_set scr off (Char.unsafe_chr (lo land 0xff))
   | 2 ->
       Bytes.unsafe_set scr off (Char.unsafe_chr (lo land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((lo lsr 8) land 0xff))
   | 4 ->
       Bytes.unsafe_set scr off (Char.unsafe_chr (lo land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((lo lsr 8) land 0xff));
       Bytes.unsafe_set scr (off + 2)
         (Char.unsafe_chr ((lo lsr 16) land 0xff));
       Bytes.unsafe_set scr (off + 3)
         (Char.unsafe_chr ((lo lsr 24) land 0xff))
   | 8 ->
       let hi = Int64.to_int (Int64.shift_right_logical v 32) in
       Bytes.unsafe_set scr off (Char.unsafe_chr (lo land 0xff));
       Bytes.unsafe_set scr (off + 1)
         (Char.unsafe_chr ((lo lsr 8) land 0xff));
       Bytes.unsafe_set scr (off + 2)
         (Char.unsafe_chr ((lo lsr 16) land 0xff));
       Bytes.unsafe_set scr (off + 3)
         (Char.unsafe_chr ((lo lsr 24) land 0xff));
       Bytes.unsafe_set scr (off + 4) (Char.unsafe_chr (hi land 0xff));
       Bytes.unsafe_set scr (off + 5)
         (Char.unsafe_chr ((hi lsr 8) land 0xff));
       Bytes.unsafe_set scr (off + 6)
         (Char.unsafe_chr ((hi lsr 16) land 0xff));
       Bytes.unsafe_set scr (off + 7)
         (Char.unsafe_chr ((hi lsr 24) land 0xff))
   | _ ->
       for k = 0 to n - 1 do
         Bytes.set scr (off + k)
           (Char.chr
              (Int64.to_int
                 (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xffL)))
       done);
  off + n

let modrm_byte reg_idx md rm =
  (md lsl 6) lor ((reg_idx land 7) lsl 3) lor (rm land 7)

let sib_byte scale idx base =
  (scale_bits scale lsl 6) lor ((idx land 7) lsl 3) lor (base land 7)

let check_addr_reg r =
  if r.rwidth <> 64 then fail "address register %s is not 64-bit" r.rname;
  reg_index r

(* head room reserved before the r/m plan for legacy+REX+opcode
   (at most 3+1+3 bytes on every emit_rm call site) *)
let rm_head = 8

(* Fill st.rm_scratch[off..off+rm_len) with modrm[/sib][/disp] and
   the rex/reloc side fields (rm_reloc_off relative to off).
   Byte output identical to the old offset-0 plan. *)
let mem_plan_into st off (m : mem) (reg_idx : int) : unit =
  let scr = st.rm_scratch in
  st.rm_rex_b <- false; st.rm_rex_x <- false;
  st.rm_force_rex <- false; st.rm_reloc_off <- -1;
  match (m.mrip_label, m.mlabel) with
  | Some label, _ ->
      if m.mbase <> None || m.mindex <> None then
        fail "rip-relative with base/index";
      Bytes.set scr off (Char.chr (modrm_byte reg_idx 0 5));
      ignore (scratch_put_imm scr (off + 1) 4 0L); st.rm_len <- 5;
      st.rm_reloc_off <- 1; st.rm_reloc_ty <- 2;
      st.rm_reloc_label <- label; st.rm_reloc_add <- Int64.sub m.mdisp 4L
  | None, Some label ->
      if m.mbase <> None || m.mindex <> None then
        fail "label with base/index in mem operand";
      Bytes.set scr off (Char.chr (modrm_byte reg_idx 0 4));
      Bytes.set scr (off + 1) (Char.chr (sib_byte 1 4 5));
      ignore (scratch_put_imm scr (off + 2) 4 0L);
      st.rm_len <- 6;
      st.rm_reloc_off <- 2; st.rm_reloc_ty <- 11;
      st.rm_reloc_label <- label; st.rm_reloc_add <- m.mdisp
  | None, None ->
      (match (m.mbase, m.mindex) with
       | None, None ->
           if not (fits_i32 m.mdisp) then fail "absolute disp does not fit 32 bits";
           Bytes.set scr off (Char.chr (modrm_byte reg_idx 0 4));
           Bytes.set scr (off + 1) (Char.chr (sib_byte 1 4 5));
           ignore (scratch_put_imm scr (off + 2) 4 m.mdisp);
           st.rm_len <- 6
       | None, Some (idx, scale) ->
           let ii = check_addr_reg idx in
           if ii = 4 then fail "rsp cannot be an index register";
           if not (fits_i32 m.mdisp) then fail "disp does not fit 32 bits";
           Bytes.set scr off (Char.chr (modrm_byte reg_idx 0 4));
           Bytes.set scr (off + 1) (Char.chr (sib_byte scale ii 5));
           ignore (scratch_put_imm scr (off + 2) 4 m.mdisp);
           st.rm_len <- 6; st.rm_rex_x <- ii >= 8
       | Some base, index ->
           let bi = check_addr_reg base in
           let disp = m.mdisp in
           let (md, disp_n) =
             if disp = 0L && (bi land 7) <> 5 then (0, 0)
             else if fits_i8 disp then (1, 1)
             else if fits_i32 disp then (2, 4)
             else fail "disp does not fit 32 bits"
           in
           (match index with
            | Some (idx, scale) ->
                let ii = check_addr_reg idx in
                if ii = 4 then fail "rsp cannot be an index register";
                Bytes.set scr off (Char.chr (modrm_byte reg_idx md 4));
                Bytes.set scr (off + 1) (Char.chr (sib_byte scale ii bi));
                ignore (scratch_put_imm scr (off + 2) disp_n disp);
                st.rm_len <- 2 + disp_n;
                st.rm_rex_b <- bi >= 8; st.rm_rex_x <- ii >= 8
            | None ->
                if (bi land 7) = 4 then begin
                  Bytes.set scr off (Char.chr (modrm_byte reg_idx md 4));
                  Bytes.set scr (off + 1) (Char.chr (sib_byte 1 4 bi));
                  ignore (scratch_put_imm scr (off + 2) disp_n disp);
                  st.rm_len <- 2 + disp_n
                end else begin
                  Bytes.set scr off (Char.chr (modrm_byte reg_idx md bi));
                  ignore (scratch_put_imm scr (off + 1) disp_n disp);
                  st.rm_len <- 1 + disp_n
                end;
                st.rm_rex_b <- bi >= 8))

let rm_plan_into st off (reg_idx : int) (op : operand) : unit =
  match op with
  | Reg r ->
      let i = reg_index r in
      Bytes.set st.rm_scratch off
        (Char.chr (0xc0 lor ((reg_idx land 7) lsl 3) lor (i land 7)));
      st.rm_len <- 1;
      st.rm_rex_b <- i >= 8; st.rm_rex_x <- false;
      st.rm_reloc_off <- -1; st.rm_force_rex <- reg_needs_rex r
  | Mem m -> mem_plan_into st off m reg_idx
  | _ -> fail "operand is not reg/mem"

(* Emit legacy prefixes + REX + opcode + r/m plan + immediate into
   the current section, recording any relocation.  The whole
   instruction is assembled in rm_scratch and copied once. *)
let emit_rm st ~legacy ~w ~reg_idx ~opcode ~rm ~imm_n ~imm_v ~force_rex =
  rm_plan_into st rm_head reg_idx rm;
  let rex_r = reg_idx >= 8 in
  let has_rex =
    w || rex_r || st.rm_rex_x || st.rm_rex_b || force_rex
    || st.rm_force_rex
  in
  let legacy_len = legacy lsr 32 in
  let opcode_len = opcode lsr 32 in
  let prefix_len =
    legacy_len + (if has_rex then 1 else 0) + opcode_len
  in
  if prefix_len > rm_head then fail "instruction prefix exceeds scratch head";
  let scr = st.rm_scratch in
  let start = rm_head - prefix_len in
  (* cold17: direct prefix writes for the lengths the hot call
     sites produce (legacy 0/1, opcode 1/2); scratch_put_packed
     stays for any other length.  Writes land in
     [start, rm_head), bounded as in scratch_put_packed. *)
  let pos =
    if legacy_len = 0 then start
    else if legacy_len = 1 then begin
      Bytes.unsafe_set scr start (Char.unsafe_chr (legacy land 0xff));
      start + 1
    end else scratch_put_packed scr start legacy
  in
  let pos =
    if has_rex then begin
      Bytes.unsafe_set scr pos
        (Char.unsafe_chr
           (0x40 lor (if w then 8 else 0) lor (if rex_r then 4 else 0)
            lor (if st.rm_rex_x then 2 else 0)
            lor (if st.rm_rex_b then 1 else 0)));
      pos + 1
    end else pos
  in
  let pos =
    if opcode_len = 1 then begin
      Bytes.unsafe_set scr pos (Char.unsafe_chr (opcode land 0xff));
      pos + 1
    end else if opcode_len = 2 then begin
      Bytes.unsafe_set scr pos (Char.unsafe_chr (opcode land 0xff));
      Bytes.unsafe_set scr (pos + 1)
        (Char.unsafe_chr ((opcode lsr 8) land 0xff));
      pos + 2
    end else scratch_put_packed scr pos opcode
  in
  (* pos = rm_head here by construction of prefix_len *)
  let total = prefix_len + st.rm_len + imm_n in
  if imm_n > 0 then
    ignore (scratch_put_imm scr (pos + st.rm_len) imm_n imm_v);
  let sec =
    match st.cur_sec with Some s -> s | None -> cur_section st
  in
  let plan_off = sec.slen + prefix_len in
  if sec.slen + total > Bytes.length sec.sbytes then
    sec_ensure sec total;
  Bytes.blit scr start sec.sbytes sec.slen total;
  sec.slen <- sec.slen + total;
  if st.rm_reloc_off >= 0 then begin
    reference st st.rm_reloc_label;
    st.relocs <-
      { rsec = st.cur; roff = plan_off + st.rm_reloc_off;
        rtype = st.rm_reloc_ty; rlabel = st.rm_reloc_label;
        (* PC32 addend is relative to the disp32 field, but the
           CPU displacement is relative to the end of the whole
           instruction: a trailing immediate (cmp [rip+sym],0,
           mov [rip+sym],imm32) must come off the addend too,
           else the operand reads imm_n bytes past the symbol
           (sa_heap_mt+1 misjudged the heap as multithreaded) *)
        radd =
          (if st.rm_reloc_ty = 2
           then Int64.sub st.rm_reloc_add (Int64.of_int imm_n)
           else st.rm_reloc_add) } :: st.relocs
  end

let emit_packed st p =
  let sec =
    match st.cur_sec with Some s -> s | None -> cur_section st
  in
  let n = p lsr 32 in
  if sec.slen + n > Bytes.length sec.sbytes then sec_ensure sec n;
  ignore (scratch_put_packed sec.sbytes sec.slen p);
  sec.slen <- sec.slen + n

let emit_packed_imm st p n v =
  let sec =
    match st.cur_sec with Some s -> s | None -> cur_section st
  in
  let total = (p lsr 32) + n in
  if sec.slen + total > Bytes.length sec.sbytes then
    sec_ensure sec total;
  let pos = scratch_put_packed sec.sbytes sec.slen p in
  ignore (scratch_put_imm sec.sbytes pos n v);
  sec.slen <- sec.slen + total

(* width prefixes: 66 for 16-bit, REX.W for 64-bit *)
let width_packed = function 16 -> pack1 0x66 | _ -> 0
let width_w = function 64 -> true | _ -> false

let check_mem_width m width =
  if m.mwidth <> 0 && m.mwidth <> width then
    fail "mem operand width %d, expected %d" m.mwidth width

let operand_width = function
  | Reg r -> r.rwidth
  | Mem m -> m.mwidth
  | _ -> 0

(* ---------- condition codes ---------- *)

(* Zero-allocation condition-code match at [off]: the j<cc>/set<cc>/
   cmov<cc> guards in encode_inst run for every mnemonic that falls
   through the earlier arms, and the old strip_prefix guard allocated
   two substrings per guard per instruction.  Returns -1 for invalid.
   Alias table: o no b/c/nae ae/nb/nc e/z ne/nz be/na a/nbe
   s ns p/pe np/po l/nge ge/nl le/ng g/nle. *)
let cc_code_at s off =
  let n = String.length s - off in
  if n = 1 then
    match s.[off] with
    | 'o' -> 0 | 'b' | 'c' -> 2 | 'e' | 'z' -> 4 | 'a' -> 7
    | 's' -> 8 | 'p' -> 10 | 'l' -> 12 | 'g' -> 15
    | _ -> -1
  else if n = 2 then
    match s.[off], s.[off + 1] with
    | 'n', 'o' -> 1 | 'a', 'e' | 'n', 'b' | 'n', 'c' -> 3
    | 'n', 'e' | 'n', 'z' -> 5 | 'b', 'e' | 'n', 'a' -> 6
    | 'n', 's' -> 9 | 'p', 'e' -> 10 | 'n', 'p' | 'p', 'o' -> 11
    | 'g', 'e' | 'n', 'l' -> 13 | 'l', 'e' | 'n', 'g' -> 14
    | _ -> -1
  else if n = 3 then
    match s.[off], s.[off + 1], s.[off + 2] with
    | 'n', 'a', 'e' -> 2 | 'n', 'b', 'e' -> 7
    | 'n', 'g', 'e' -> 12 | 'n', 'l', 'e' -> 15
    | _ -> -1
  else -1

(* ---------- instruction encoding ---------- *)

(* r/m, imm group 80/81/83 with /ext *)
let emit_rm_imm st ~ext ~width ~rm ~v ~legacy_extra =
  let legacy = append_packed legacy_extra (width_packed width) in
  if width = 8 then begin
    check_imm_width 8 v;
    emit_rm st ~legacy ~w:false ~reg_idx:ext ~opcode:(pack1 (0x80)) ~rm
      ~imm_n:1 ~imm_v:v ~force_rex:false
  end else if fits_i8 v then
    emit_rm st ~legacy ~w:(width_w width) ~reg_idx:ext
      ~opcode:(pack1 (0x83)) ~rm ~imm_n:1 ~imm_v:v ~force_rex:false
  else begin
    check_imm_sext width v;
    emit_rm st ~legacy ~w:(width_w width) ~reg_idx:ext
      ~opcode:(pack1 (0x81)) ~rm ~imm_n:(min 4 (width / 8)) ~imm_v:v
      ~force_rex:false
  end

let encode_alu st ext mnem legacy ops =
  let base = ext * 8 in
  match ops with
  | [ (Reg d as rm); Reg s ] ->
      if d.rwidth <> s.rwidth || is_xmm d then
        fail "%s reg,reg width mismatch" mnem;
      emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
        ~w:(width_w d.rwidth) ~reg_idx:(reg_index s)
        ~opcode:(pack1 (base + (if d.rwidth = 8 then 0 else 1)))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
  | [ Reg d; (Mem m as rm) ] ->
      check_mem_width m d.rwidth;
      emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
        ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
        ~opcode:(pack1 (base + (if d.rwidth = 8 then 2 else 3)))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex d)
  | [ (Mem m as rm); Reg s ] ->
      check_mem_width m s.rwidth;
      emit_rm st ~legacy:(append_packed legacy (width_packed s.rwidth))
        ~w:(width_w s.rwidth) ~reg_idx:(reg_index s)
        ~opcode:(pack1 (base + (if s.rwidth = 8 then 0 else 1)))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
  | [ (Reg d as rm); Imm v ] ->
      if is_xmm d then fail "%s xmm,imm" mnem;
      emit_rm_imm st ~ext ~width:d.rwidth ~rm ~v
        ~legacy_extra:legacy
  | [ (Mem m as rm); Imm v ] ->
      if m.mwidth = 0 then fail "%s mem,imm without size qualifier" mnem;
      emit_rm_imm st ~ext ~width:m.mwidth ~rm ~v
        ~legacy_extra:legacy
  | _ -> fail "unsupported %s shape" mnem

let encode_mov st mnem legacy ops =
  ignore mnem;
  match ops with
  | [ (Reg d as rm); Reg s ] when not (is_xmm d) && not (is_xmm s) ->
      if d.rwidth <> s.rwidth then fail "mov reg,reg width mismatch";
      emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
        ~w:(width_w d.rwidth) ~reg_idx:(reg_index s)
        ~opcode:(pack1 (if d.rwidth = 8 then 0x88 else 0x89))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
  | [ Reg d; (Mem m as rm) ] when not (is_xmm d) ->
      check_mem_width m d.rwidth;
      emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
        ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
        ~opcode:(pack1 (if d.rwidth = 8 then 0x8a else 0x8b))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex d)
  | [ (Mem m as rm); Reg s ] when not (is_xmm s) ->
      check_mem_width m s.rwidth;
      emit_rm st ~legacy:(append_packed legacy (width_packed s.rwidth))
        ~w:(width_w s.rwidth) ~reg_idx:(reg_index s)
        ~opcode:(pack1 (if s.rwidth = 8 then 0x88 else 0x89))
        ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
  | [ (Reg d as rm); Imm v ] when not (is_xmm d) ->
      let idx = reg_index d in
      (match d.rwidth with
       | 8 ->
           check_imm_width 8 v;
           emit_packed_imm st
             (legacy
              +@ (if reg_needs_rex d || idx >= 8
                 then pack1 (0x40 lor (if idx >= 8 then 1 else 0)) else 0)
              +@ pack1 (0xb0 + (idx land 7))) 1 v
       | 16 ->
           check_imm_width 16 v;
           emit_packed_imm st
             (append_packed legacy (pack1 (0x66))
              +@ (if idx >= 8 then pack1 (0x41) else 0)
              +@ pack1 (0xb8 + (idx land 7))) 2 v
       | 32 ->
           check_imm_width 32 v;
           emit_packed_imm st
             (legacy
              +@ (if idx >= 8 then pack1 (0x41) else 0)
              +@ pack1 (0xb8 + (idx land 7))) 4 v
       | 64 ->
           if fits_i32 v then
             (* mov r64, imm32 sign-extended (as encoding) *)
             emit_rm st ~legacy ~w:true ~reg_idx:0 ~opcode:(pack1 (0xc7))
               ~rm ~imm_n:4 ~imm_v:v ~force_rex:false
           else if fits_u32 v then
             (* mov r32, imm32 zero-extends *)
             emit_packed_imm st
               (legacy
                +@ (if idx >= 8 then pack1 (0x41) else 0)
                +@ pack1 (0xb8 + (idx land 7))) 4 v
           else
             emit_packed_imm st
               (append_packed legacy (pack1 (0x48 lor (if idx >= 8 then 1 else 0)))
                +@ pack1 (0xb8 + (idx land 7))) 8 v
       | _ -> fail "mov reg width %d" d.rwidth)
  | [ (Mem m as rm); Imm v ] ->
      if m.mwidth = 0 then fail "mov mem,imm without size qualifier";
      if m.mwidth = 64 && not (fits_i32 v) then
        fail "mov qword mem, imm does not fit sign-extended 32 bits";
      check_imm_width m.mwidth v;
      emit_rm st ~legacy:(append_packed legacy (width_packed m.mwidth))
        ~w:(width_w m.mwidth) ~reg_idx:0
        ~opcode:(pack1 (if m.mwidth = 8 then 0xc6 else 0xc7))
        ~rm
        ~imm_n:(min 4 (m.mwidth / 8)) ~imm_v:v ~force_rex:false
  | [ Reg d; Label label ] when not (is_xmm d) ->
      (* mov reg, symbol: imm64/imm32 with absolute relocation *)
      reference st label;
      let sec = cur_section st in
      let idx = reg_index d in
      (match d.rwidth with
       | 64 ->
           let p =
             append_packed legacy (pack1 (0x48 lor (if idx >= 8 then 1 else 0)))
             +@ pack1 (0xb8 + (idx land 7)) in
           let off = sec.slen + (p lsr 32) in
           emit_packed_imm st p 8 0L;
           st.relocs <-
             { rsec = st.cur; roff = off; rtype = 1; rlabel = label;
               radd = 0L } :: st.relocs
       | 32 ->
           let p =
             legacy +@ (if idx >= 8 then pack1 (0x41) else 0)
             +@ pack1 (0xb8 + (idx land 7)) in
           let off = sec.slen + (p lsr 32) in
           emit_packed_imm st p 4 0L;
           st.relocs <-
             { rsec = st.cur; roff = off; rtype = 10; rlabel = label;
               radd = 0L } :: st.relocs
       | _ -> fail "mov reg,label width %d" d.rwidth)
  | _ -> fail "unsupported mov shape"

let encode_branch st mnem ops =
  match ops with
  | [ Label label ] ->
      let sec = cur_section st in
      let kind = ref 0 in
      let p =
        if mnem = "call" then pack1 (0xe8)
        else if mnem = "jmp" then begin kind := 1; pack1 (0xe9) end
        else if String.length mnem > 1 && mnem.[0] = 'j' then begin
          let code = cc_code_at mnem 1 in
          if code >= 0 then begin
            kind := 2 + code; pack2 (0x0f) (0x80 + code)
          end
          else
            fail "unknown condition code %s"
              (String.sub mnem 1 (String.length mnem - 1))
        end else fail "unsupported branch %s" mnem
      in
      let off = sec.slen + (p lsr 32) in
      emit_packed_imm st p 4 0L;
      if not (is_local_label label) then reference st label;
      st.fixups <-
        { fsec = st.cur; foff = off; fstart = sec.slen - (p lsr 32) - 4;
          fkind = !kind; fshort = false; flabel = label;
          fplt = (mnem = "call" || mnem = "jmp") } :: st.fixups
  | [ (Reg _ | Mem _) as rm ] when mnem = "call" || mnem = "jmp" ->
      let width = operand_width rm in
      if width <> 0 && width <> 64 then
        fail "%s indirect width %d" mnem width;
      emit_rm st ~legacy:0 ~w:false
        ~reg_idx:(if mnem = "call" then 2 else 4)
        ~opcode:(pack1 (0xff)) ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
  | _ -> fail "unsupported %s shape" mnem

let lockable = function
  | "add" | "adc" | "and" | "btc" | "btr" | "bts" | "cmpxchg" | "dec"
  | "inc" | "neg" | "not" | "or" | "sbb" | "sub" | "xor" | "xadd"
  | "xchg" -> true
  | _ -> false

(* packed extra+opcode bytes; 0 = not a string op (real entries
   are at least one byte), so guards allocate no Some/tuple *)
let string_op = function
  | "movsb" -> pack1 0xa4 | "movsw" -> pack2 0x66 0xa5
  | "movsl" -> pack1 0xa5 | "movsq" -> pack2 0x48 0xa5
  | "stosb" -> pack1 0xaa | "stosw" -> pack2 0x66 0xab
  | "stosl" -> pack1 0xab | "stosq" -> pack2 0x48 0xab
  | "lodsb" -> pack1 0xac | "lodsw" -> pack2 0x66 0xad
  | "lodsl" -> pack1 0xad | "lodsq" -> pack2 0x48 0xad
  | "scasb" -> pack1 0xae | "scasq" -> pack2 0x48 0xaf
  | "cmpsb" -> pack1 0xa6 | "cmpsq" -> pack2 0x48 0xa7
  | _ -> 0

(* SSE binary xmm, r/m with mandatory prefix *)
let sse_binary = function
  | "addsd" -> 0x58 lor (pack1 0xf2 lsl 8) | "mulsd" -> 0x59 lor (pack1 0xf2 lsl 8)
  | "subsd" -> 0x5c lor (pack1 0xf2 lsl 8) | "divsd" -> 0x5e lor (pack1 0xf2 lsl 8)
  | "minsd" -> 0x5d lor (pack1 0xf2 lsl 8) | "maxsd" -> 0x5f lor (pack1 0xf2 lsl 8)
  | "addss" -> 0x58 lor (pack1 0xf3 lsl 8) | "mulss" -> 0x59 lor (pack1 0xf3 lsl 8)
  | "subss" -> 0x5c lor (pack1 0xf3 lsl 8) | "divss" -> 0x5e lor (pack1 0xf3 lsl 8)
  | "minss" -> 0x5d lor (pack1 0xf3 lsl 8) | "maxss" -> 0x5f lor (pack1 0xf3 lsl 8)
  | "xorps" -> 0x57 | "xorpd" -> 0x57 lor (pack1 0x66 lsl 8)
  | "andps" -> 0x54 | "andpd" -> 0x54 lor (pack1 0x66 lsl 8)
  | "orps" -> 0x56 | "orpd" -> 0x56 lor (pack1 0x66 lsl 8)
  | "addps" -> 0x58 | "addpd" -> 0x58 lor (pack1 0x66 lsl 8)
  | "mulps" -> 0x59 | "mulpd" -> 0x59 lor (pack1 0x66 lsl 8)
  | "subps" -> 0x5c | "subpd" -> 0x5c lor (pack1 0x66 lsl 8)
  | "ucomisd" -> 0x2e lor (pack1 0x66 lsl 8) | "comisd" -> 0x2f lor (pack1 0x66 lsl 8)
  | "ucomiss" -> 0x2e | "comiss" -> 0x2f
  | _ -> 0

let encode_inst st mnem prefix ops =
  (* high-byte regs (ah/ch/dh/bh) cannot coexist with a REX
     prefix: index 4-7 would decode as spl/bpl/sil/dil.
     Any REX-requiring sibling operand falls back to as. *)
  if List.exists (function Reg r -> is_high_byte r | _ -> false) ops then begin
    let rex_sibling = function
      | Reg r -> reg_needs_rex r || reg_index r >= 8
      | Mem m ->
          (match m.mbase with Some r -> reg_index r >= 8 | None -> false)
          || (match m.mindex with
              | Some (r, _) -> reg_index r >= 8 | None -> false)
      | _ -> false
    in
    if List.exists rex_sibling ops then
      fail "high-byte register with REX-requiring operand"
  end;
  let legacy =
    match prefix with
    | None -> 0
    | Some "lock" ->
        if not (lockable mnem) then fail "lock prefix on %s" mnem;
        (* lock is only defined with a memory destination (first
           operand of every lockable family; sole operand of
           inc/dec/neg/not); a register destination is #UD and
           as rejects it, so fall back rather than emit it.
           xchg reg,mem also falls back: safe, as accepts it. *)
        (match ops with
         | Mem _ :: _ -> ()
         | _ -> fail "lock %s without memory destination" mnem);
        pack1 0xf0
    | Some "rep" ->
        (if string_op mnem <> 0 then pack1 0xf3
         else fail "rep prefix on %s" mnem)
    | Some ("repe" | "repne") as p ->
        (match mnem with
         | "cmpsb" | "cmpsq" | "scasb" | "scasq" ->
             pack1 (if p = Some "repe" then 0xf3 else 0xf2)
         | _ -> fail "%s prefix on %s"
                  (match p with Some s -> s | None -> "") mnem)
    | Some other -> fail "unsupported prefix %s" other
  in
  if st.cur_no_inst then
    fail "instruction in %s section" st.cur;
  match mnem with
  (* hot arms first (AR encode): corpus order mov >> lea/call/
     alu/jcc/test/shift; literal alu arms pass ext directly
     instead of a guard that recomputed alu_ext in encode_alu.
     Guard arms below are disjoint from every literal above
     them (jcc vs jmp checked by cc_code), so reordering is
     semantics-preserving. *)
  | "mov" -> encode_mov st mnem legacy ops
  | "movabs" ->
      (match ops with
       | [ Reg d; Imm v ] when d.rwidth = 64 ->
           let idx = reg_index d in
           emit_packed_imm st
             (append_packed legacy (pack1 (0x48 lor (if idx >= 8 then 1 else 0)))
              +@ pack1 (0xb8 + (idx land 7))) 8 v
       | [ Reg _; Label _ ] -> encode_mov st mnem legacy ops
       | _ -> fail "unsupported movabs shape")
  | "lea" ->
      (match ops with
       | [ Reg d; (Mem _ as rm) ] when not (is_xmm d) ->
           emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
             ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
             ~opcode:(pack1 (0x8d)) ~rm ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex d)
       | _ -> fail "unsupported lea shape")
  | "call" | "jmp" ->
      if legacy <> 0 then fail "prefix on %s" mnem;
      encode_branch st mnem ops
  | _ when String.length mnem > 1 && mnem.[0] = 'j'
           && cc_code_at mnem 1 >= 0 ->
      if legacy <> 0 then fail "prefix on %s" mnem;
      encode_branch st mnem ops
  | "add" -> encode_alu st 0 mnem legacy ops
  | "or" -> encode_alu st 1 mnem legacy ops
  | "adc" -> encode_alu st 2 mnem legacy ops
  | "sbb" -> encode_alu st 3 mnem legacy ops
  | "and" -> encode_alu st 4 mnem legacy ops
  | "sub" -> encode_alu st 5 mnem legacy ops
  | "xor" -> encode_alu st 6 mnem legacy ops
  | "cmp" -> encode_alu st 7 mnem legacy ops
  | "test" ->
      (match ops with
       | [ (Reg _ | Mem _) as rm; Reg s ] ->
           let width = s.rwidth in
           if is_xmm s then fail "test xmm";
           (match rm with Mem m -> check_mem_width m width | _ -> ());
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:(reg_index s)
             ~opcode:(pack1 (if width = 8 then 0x84 else 0x85))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
       | [ (Reg _ | Mem _) as rm; Imm v ] ->
           let width = operand_width rm in
           if width = 0 then fail "test mem,imm without size qualifier";
           check_imm_sext width v;
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:0
             ~opcode:(pack1 (if width = 8 then 0xf6 else 0xf7))
             ~rm ~imm_n:(min 4 (width / 8)) ~imm_v:v
             ~force_rex:false
       | _ -> fail "unsupported test shape")
  | "shl" | "shr" | "sar" | "rol" | "ror" | "rcl" | "rcr" ->
      let ext =
        match mnem with
        | "rol" -> 0 | "ror" -> 1 | "rcl" -> 2 | "rcr" -> 3
        | "shl" -> 4 | "shr" -> 5 | _ -> 7
      in
      (match ops with
       | [ (Reg _ | Mem _) as rm; Imm v ] ->
           let width = operand_width rm in
           if width = 0 then fail "%s mem,imm without size qualifier" mnem;
           if v = 1L then
             emit_rm st ~legacy:(append_packed legacy (width_packed width))
               ~w:(width_w width) ~reg_idx:ext
               ~opcode:(pack1 (if width = 8 then 0xd0 else 0xd1))
               ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
           else begin
             check_imm_width 8 v;
             emit_rm st ~legacy:(append_packed legacy (width_packed width))
               ~w:(width_w width) ~reg_idx:ext
               ~opcode:(pack1 (if width = 8 then 0xc0 else 0xc1))
               ~rm ~imm_n:1 ~imm_v:v ~force_rex:false
           end
       | [ (Reg _ | Mem _) as rm; Reg c ] ->
           if c.rname <> "cl" then fail "%s count register is not cl" mnem;
           let width = operand_width rm in
           if width = 0 then fail "%s mem,cl without size qualifier" mnem;
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:ext
             ~opcode:(pack1 (if width = 8 then 0xd2 else 0xd3))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "imul" ->
      (match ops with
       | [ (Reg _ | Mem _) as rm ] ->
           let width = operand_width rm in
           if width = 0 then fail "imul mem without size qualifier";
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:5
             ~opcode:(pack1 (if width = 8 then 0xf6 else 0xf7))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | [ Reg d; (Reg _ | Mem _) as src ] when not (is_xmm d) ->
           (match src with Mem m -> check_mem_width m d.rwidth | _ -> ());
           emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
             ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
             ~opcode:(pack2 (0x0f) (0xaf)) ~rm:src ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex d)
       | [ Reg d; Imm v ] when not (is_xmm d) ->
           (* two-operand imul r64, imm (pin-direct mul) *)
           if fits_i8 v then
             emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
               ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
               ~opcode:(pack1 (0x6b)) ~rm:(Reg d) ~imm_n:1 ~imm_v:v
               ~force_rex:(reg_needs_rex d)
           else begin
             check_imm_sext d.rwidth v;
             emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
               ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
               ~opcode:(pack1 (0x69)) ~rm:(Reg d)
               ~imm_n:(min 4 (d.rwidth / 8)) ~imm_v:v
               ~force_rex:(reg_needs_rex d)
           end
       | [ Reg d; (Reg _ | Mem _) as src; Imm v ] when not (is_xmm d) ->
           (match src with Mem m -> check_mem_width m d.rwidth | _ -> ());
           if fits_i8 v then
             emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
               ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
               ~opcode:(pack1 (0x6b)) ~rm:src ~imm_n:1 ~imm_v:v
               ~force_rex:(reg_needs_rex d)
           else begin
             check_imm_sext d.rwidth v;
             emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
               ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
               ~opcode:(pack1 (0x69)) ~rm:src
               ~imm_n:(min 4 (d.rwidth / 8)) ~imm_v:v
               ~force_rex:(reg_needs_rex d)
           end
       | _ -> fail "unsupported imul shape")
  | "movzx" | "movsx" ->
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when not (is_xmm d) ->
           let sw = operand_width src in
           (* movsx with a 32-bit source is the movsxd encoding
              (63 /r, REX.W iff dest is 64-bit); GNU as accepts
              both spellings, e.g. the Unix stat runtime block
              movsx rax, dword ptr [rax+24].  movzx 32-bit is
              rejected by as, so it still falls back. *)
           if mnem = "movsx" && sw = 32 then begin
             if d.rwidth <> 64 && d.rwidth <> 32 then
               fail "movsx dest width %d for 32-bit source" d.rwidth;
             emit_rm st ~legacy ~w:(width_w d.rwidth)
               ~reg_idx:(reg_index d) ~opcode:(pack1 (0x63)) ~rm:src
               ~imm_n:0 ~imm_v:0L ~force_rex:false
           end else begin
             if sw <> 8 && sw <> 16 then
               fail "%s source width %d" mnem sw;
             if d.rwidth <= sw then fail "%s dest not wider than source" mnem;
             let opcode =
               match (mnem, sw) with
               | "movzx", 8 -> 0xb6 | "movzx", _ -> 0xb7
               | _, 8 -> 0xbe | _, _ -> 0xbf
             in
             emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
               ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
               ~opcode:(pack2 (0x0f) (opcode)) ~rm:src ~imm_n:0 ~imm_v:0L
               ~force_rex:(reg_needs_rex d)
           end
       | _ -> fail "unsupported %s shape" mnem)
  | "push" ->
      (match ops with
       | [ Reg r ] when r.rwidth = 64 ->
           let idx = reg_index r in
           emit_packed st
             (legacy +@ (if idx >= 8 then pack1 (0x41) else 0)
              +@ pack1 (0x50 + (idx land 7)))
       | [ Imm v ] ->
           if fits_i8 v then
             emit_packed_imm st (append_packed legacy (pack1 (0x6a))) 1 v
           else if fits_i32 v then
             emit_packed_imm st (append_packed legacy (pack1 (0x68))) 4 v
           else fail "push imm does not fit 32 bits"
       | [ (Mem m as rm) ] ->
           check_mem_width m 64;
           emit_rm st ~legacy ~w:false ~reg_idx:6 ~opcode:(pack1 (0xff))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported push shape")
  | "pop" ->
      (match ops with
       | [ Reg r ] when r.rwidth = 64 ->
           let idx = reg_index r in
           emit_packed st
             (legacy +@ (if idx >= 8 then pack1 (0x41) else 0)
              +@ pack1 (0x58 + (idx land 7)))
       | [ (Mem m as rm) ] ->
           check_mem_width m 64;
           emit_rm st ~legacy ~w:false ~reg_idx:0 ~opcode:(pack1 (0x8f))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported pop shape")
  | "ret" ->
      (match ops with
       | [] -> emit_packed st (append_packed legacy (pack1 (0xc3)))
       | [ Imm v ] ->
           check_imm_width 16 v;
           emit_packed_imm st (append_packed legacy (pack1 (0xc2))) 2 v
       | _ -> fail "unsupported ret shape")
  | "xchg" ->
      (match ops with
       | [ (Reg _ | Mem _) as rm; Reg s ]
       | [ Reg s; Mem _ as rm ] ->
           let width = s.rwidth in
           if is_xmm s then fail "xchg xmm";
           (match rm with
            | Mem m -> check_mem_width m width
            | Reg d -> if d.rwidth <> width then fail "xchg width mismatch"
            | _ -> ());
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:(reg_index s)
             ~opcode:(pack1 (if width = 8 then 0x86 else 0x87))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:(reg_needs_rex s)
       | _ -> fail "unsupported xchg shape")
  | "movsxd" ->
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ]
         when (d.rwidth = 64 || d.rwidth = 32) && operand_width src = 32 ->
           emit_rm st ~legacy ~w:(width_w d.rwidth)
             ~reg_idx:(reg_index d) ~opcode:(pack1 (0x63)) ~rm:src ~imm_n:0 ~imm_v:0L
             ~force_rex:false
       | _ -> fail "unsupported movsxd shape")
  | "leave" -> if ops = [] then emit_packed st (append_packed legacy (pack1 (0xc9)))
               else fail "leave with operands"
  | "nop" ->
      (match ops with
       | [] -> emit_packed st (append_packed legacy (pack1 (0x90)))
       | [ (Reg _ | Mem _) as rm ] ->
           emit_rm st ~legacy ~w:false ~reg_idx:0
             ~opcode:(pack2 (0x0f) (0x1f)) ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported nop shape")
  | "pause" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xf3) (0x90))
  | "mfence" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack3 (0x0f) (0xae) (0xf0))
  | "sfence" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack3 (0x0f) (0xae) (0xf8))
  | "lfence" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack3 (0x0f) (0xae) (0xe8))
  | "rdtsc" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x0f) (0x31))
  | "syscall" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x0f) (0x05))
  | "ud2" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x0f) (0x0b))
  | "cld" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack1 (0xfc))
  | "std" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack1 (0xfd))
  | "hlt" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack1 (0xf4))
  | "int3" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack1 (0xcc))
  | "int" ->
      (match ops with
       | [ Imm v ] -> check_imm_width 8 v;
                      emit_packed_imm st (pack1 0xcd) 1 v
       | _ -> fail "unsupported int shape")
  | "cqo" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x48) (0x99))
  | "cdq" | "cltd" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack1 (0x99))
  | "cwd" | "cwtd" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x66) (0x99))
  | "cltq" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x48) (0x98))
  | "cbtw" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0x66) (0x98))
  | "mul" | "div" | "idiv" | "neg" | "not" ->
      let ext =
        match mnem with
        | "not" -> 2 | "neg" -> 3 | "mul" -> 4 | "div" -> 6 | _ -> 7
      in
      (match ops with
       | [ (Reg _ | Mem _) as rm ] ->
           let width = operand_width rm in
           if width = 0 then fail "%s mem without size qualifier" mnem;
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:ext
             ~opcode:(pack1 (if width = 8 then 0xf6 else 0xf7))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "inc" | "dec" ->
      let ext = if mnem = "inc" then 0 else 1 in
      (match ops with
       | [ (Reg _ | Mem _) as rm ] ->
           let width = operand_width rm in
           if width = 0 then fail "%s mem without size qualifier" mnem;
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:ext
             ~opcode:(pack1 (if width = 8 then 0xfe else 0xff))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "bt" | "bts" | "btr" | "btc" ->
      let ext =
        match mnem with "bt" -> 4 | "bts" -> 5 | "btr" -> 6 | _ -> 7
      in
      let opcode =
        match mnem with
        | "bt" -> 0xa3 | "bts" -> 0xab | "btr" -> 0xb3 | _ -> 0xbb
      in
      (match ops with
       | [ (Reg _ | Mem _) as rm; Reg s ] ->
           (match rm with Mem m -> check_mem_width m s.rwidth | _ -> ());
           emit_rm st ~legacy:(append_packed legacy (width_packed s.rwidth))
             ~w:(width_w s.rwidth) ~reg_idx:(reg_index s)
             ~opcode:(pack2 (0x0f) (opcode)) ~rm ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex s)
       | [ (Reg _ | Mem _) as rm; Imm v ] ->
           let width = operand_width rm in
           if width = 0 then fail "%s mem,imm without size qualifier" mnem;
           check_imm_width 8 v;
           emit_rm st ~legacy:(append_packed legacy (width_packed width))
             ~w:(width_w width) ~reg_idx:ext
             ~opcode:(pack2 (0x0f) (0xba)) ~rm ~imm_n:1 ~imm_v:v
             ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "cmpxchg" | "xadd" ->
      (match ops with
       | [ (Reg _ | Mem _) as rm; Reg s ] when not (is_xmm s) ->
           (match rm with Mem m -> check_mem_width m s.rwidth | _ -> ());
           let opcode =
             if mnem = "cmpxchg"
             then (if s.rwidth = 8 then 0xb0 else 0xb1)
             else (if s.rwidth = 8 then 0xc0 else 0xc1)
           in
           emit_rm st ~legacy:(append_packed legacy (width_packed s.rwidth))
             ~w:(width_w s.rwidth) ~reg_idx:(reg_index s)
             ~opcode:(pack2 (0x0f) (opcode)) ~rm ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex s)
       | _ -> fail "unsupported %s shape" mnem)
  | _ when String.length mnem > 3 && mnem.[0] = 's' && mnem.[1] = 'e'
           && mnem.[2] = 't' && cc_code_at mnem 3 >= 0 ->
      (match ops with
       | [ (Reg _ | Mem _) as rm ] ->
           let width = operand_width rm in
           if width <> 0 && width <> 8 then fail "%s width %d" mnem width;
           emit_rm st ~legacy ~w:false ~reg_idx:0
             ~opcode:(pack2 (0x0f) (0x90 + cc_code_at mnem 3)) ~rm ~imm_n:0 ~imm_v:0L
             ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | _ when String.length mnem > 4 && mnem.[0] = 'c' && mnem.[1] = 'm'
           && mnem.[2] = 'o' && mnem.[3] = 'v' && cc_code_at mnem 4 >= 0 ->
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when not (is_xmm d) ->
           (match src with Mem m -> check_mem_width m d.rwidth | _ -> ());
           emit_rm st ~legacy:(append_packed legacy (width_packed d.rwidth))
             ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
             ~opcode:(pack2 (0x0f) (0x40 + cc_code_at mnem 4)) ~rm:src ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex d)
       | _ -> fail "unsupported %s shape" mnem)
  | _ when string_op mnem <> 0 ->
      if ops <> [] then fail "%s with operands" mnem;
      (* REX.W (0x48) is packed ahead of the opcode, after rep *)
      emit_packed st (append_packed legacy (string_op mnem))
  | "movsd" | "movss" | "movaps" | "movapd" | "movups" | "movupd"
  | "movdqa" | "movdqu" ->
      let (pfx, load_op, store_op) =
        match mnem with
        | "movsd" -> (pack1 0xf2, 0x10, 0x11)
        | "movss" -> (pack1 0xf3, 0x10, 0x11)
        | "movaps" -> (0, 0x28, 0x29)
        | "movups" -> (0, 0x10, 0x11)
        | "movapd" -> (pack1 0x66, 0x28, 0x29)
        | "movupd" -> (pack1 0x66, 0x10, 0x11)
        | "movdqa" -> (pack1 0x66, 0x6f, 0x7f)
        | _ -> (pack1 0xf3, 0x6f, 0x7f)
      in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when is_xmm d ->
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:false
             ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (load_op))
             ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
       | [ (Mem _ as rm); Reg s ] when is_xmm s ->
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:false
             ~reg_idx:(reg_index s) ~opcode:(pack2 (0x0f) (store_op))
             ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "movq" | "movd" ->
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when is_xmm d ->
           (* movq/movd xmm, r/m : 66 [REX.W] 0F 6E ; xmm,xmm movq: F3 0F 7E *)
           (match src with
            | Reg s when is_xmm s ->
                if mnem <> "movq" then fail "movd xmm,xmm";
                emit_rm st ~legacy:(append_packed legacy (pack1 (0xf3))) ~w:false
                  ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (0x7e))
                  ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
            | _ ->
                let width = operand_width src in
                let want = if mnem = "movq" then 64 else 32 in
                if width <> 0 && width <> want then
                  fail "%s xmm source width %d" mnem width;
                emit_rm st ~legacy:(append_packed legacy (pack1 (0x66)))
                  ~w:(mnem = "movq") ~reg_idx:(reg_index d)
                  ~opcode:(pack2 (0x0f) (0x6e)) ~rm:src ~imm_n:0 ~imm_v:0L
                  ~force_rex:false)
       | [ (Reg _ | Mem _) as dst; Reg s ] when is_xmm s ->
           let width = operand_width dst in
           let want = if mnem = "movq" then 64 else 32 in
           if width <> 0 && width <> want then
             fail "%s dest width %d" mnem width;
           emit_rm st ~legacy:(append_packed legacy (pack1 (0x66)))
             ~w:(mnem = "movq") ~reg_idx:(reg_index s)
             ~opcode:(pack2 (0x0f) (0x7e)) ~rm:dst ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ when mnem = "movq" ->
           (* GAS intel movq between GP reg/mem is plain mov *)
           encode_mov st mnem legacy ops
       | _ -> fail "unsupported %s shape" mnem)
  | _ when sse_binary mnem <> 0 ->
      let v = sse_binary mnem in
      let opcode = v land 0xff and pfx = v lsr 8 in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when is_xmm d ->
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:false
             ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (opcode))
             ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "cvtsi2sd" | "cvtsi2ss" ->
      let pfx = if mnem = "cvtsi2sd" then pack1 0xf2 else pack1 0xf3 in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when is_xmm d ->
           let width = operand_width src in
           if width <> 32 && width <> 64 then
             fail "%s source width %d" mnem width;
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:(width = 64)
             ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (0x2a))
             ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "cvttsd2si" | "cvtsd2si" | "cvttss2si" | "cvtss2si" ->
      let (pfx, opcode) =
        match mnem with
        | "cvttsd2si" -> (pack1 0xf2, 0x2c)
        | "cvtsd2si" -> (pack1 0xf2, 0x2d)
        | "cvttss2si" -> (pack1 0xf3, 0x2c)
        | _ -> (pack1 0xf3, 0x2d)
      in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ]
         when d.rwidth = 32 || d.rwidth = 64 ->
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:(d.rwidth = 64)
             ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (opcode))
             ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "cvtss2sd" | "cvtsd2ss" | "sqrtsd" | "sqrtss" ->
      let (pfx, opcode) =
        match mnem with
        | "cvtss2sd" -> (pack1 0xf3, 0x5a)
        | "cvtsd2ss" -> (pack1 0xf2, 0x5a)
        | "sqrtsd" -> (pack1 0xf2, 0x51)
        | _ -> (pack1 0xf3, 0x51)
      in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when is_xmm d ->
           emit_rm st ~legacy:(append_packed legacy pfx) ~w:false
             ~reg_idx:(reg_index d) ~opcode:(pack2 (0x0f) (opcode))
             ~rm:src ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "roundsd" | "roundss" ->
      let opcode = if mnem = "roundsd" then 0x0b else 0x0a in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src; Imm v ] when is_xmm d ->
           check_imm_width 8 v;
           emit_rm st ~legacy:(append_packed legacy (pack1 (0x66))) ~w:false
             ~reg_idx:(reg_index d) ~opcode:(pack3 0x0f 0x3a (opcode))
             ~rm:src ~imm_n:1 ~imm_v:v ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "bsf" | "bsr" | "popcnt" | "lzcnt" | "tzcnt" ->
      let (pfx, opcode) =
        match mnem with
        | "bsf" -> (0, 0xbc) | "bsr" -> (0, 0xbd)
        | "popcnt" -> (pack1 0xf3, 0xb8)
        | "lzcnt" -> (pack1 0xf3, 0xbd) | _ -> (pack1 0xf3, 0xbc)
      in
      (match ops with
       | [ Reg d; (Reg _ | Mem _) as src ] when not (is_xmm d) ->
           (match src with Mem m -> check_mem_width m d.rwidth | _ -> ());
           emit_rm st ~legacy:(append_packed (append_packed legacy pfx) (width_packed d.rwidth))
             ~w:(width_w d.rwidth) ~reg_idx:(reg_index d)
             ~opcode:(pack2 (0x0f) (opcode)) ~rm:src ~imm_n:0 ~imm_v:0L
             ~force_rex:(reg_needs_rex d)
       | _ -> fail "unsupported %s shape" mnem)
  | "bswap" ->
      (match ops with
       | [ Reg r ] when r.rwidth = 32 || r.rwidth = 64 ->
           let idx = reg_index r in
           emit_packed st
             (legacy
              +@ (if r.rwidth = 64 || idx >= 8
                 then pack1 (0x40 lor (if r.rwidth = 64 then 8 else 0)
                        lor (if idx >= 8 then 1 else 0))
                 else 0)
              +@ pack2 (0x0f) (0xc8 + (idx land 7)))
       | _ -> fail "unsupported bswap shape")
  | "fld1" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xe8))
  | "fldl2t" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xe9))
  | "fldl2e" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xea))
  | "fldpi" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xeb))
  | "fldlg2" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xec))
  | "fldln2" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xed))
  | "fldz" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xee))
  | "fyl2x" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xf1))
  | "fptan" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xf2))
  | "fpatan" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xf3))
  | "fsqrt" ->
      if ops <> [] || legacy <> 0 then fail "%s with operands/prefix" mnem;
      emit_packed st (pack2 (0xd9) (0xfa))
  | "fld" | "fst" | "fstp" | "fild" | "fistp" ->
      let st_idx (r : reg) =
        if r.rwidth = 80 then Char.code r.rname.[2] - Char.code '0'
        else fail "%s register operand is not st(i)" mnem
      in
      (match ops with
       | [ Reg r ] ->
           let i = st_idx r in
           let (esc, opcode) =
             match mnem with
             | "fld" -> (0xd9, 0xc0) | "fst" -> (0xdd, 0xd0)
             | "fstp" -> (0xdd, 0xd8)
             | _ -> fail "%s st(i) unsupported" mnem
           in
           emit_packed st (pack2 (esc) (opcode + i))
       | [ (Mem m as rm) ] ->
           let (opcode, ext) =
             match (mnem, m.mwidth) with
             | "fld", 32 -> (0xd9, 0) | "fld", 64 -> (0xdd, 0)
             | "fst", 32 -> (0xd9, 2) | "fst", 64 -> (0xdd, 2)
             | "fstp", 32 -> (0xd9, 3) | "fstp", 64 -> (0xdd, 3)
             | "fild", 32 -> (0xdb, 0) | "fild", 64 -> (0xdf, 5)
             | "fistp", 32 -> (0xdb, 3) | "fistp", 64 -> (0xdf, 7)
             | _ -> fail "%s mem width %d" mnem m.mwidth
           in
           emit_rm st ~legacy ~w:false ~reg_idx:ext
             ~opcode:(pack1 (opcode)) ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | "fadd" | "fmul" | "fsub" | "fdiv"
  | "faddp" | "fmulp" | "fsubp" | "fdivp" ->
      let pop_form = String.length mnem = 5 in
      let base =
        match mnem with
        | "fadd" | "faddp" -> 0xc0 | "fmul" | "fmulp" -> 0xc8
        | "fsub" | "fsubp" -> 0xe0 | _ -> 0xf0
      in
      let st_idx (r : reg) =
        if r.rwidth = 80 then Char.code r.rname.[2] - Char.code '0'
        else fail "%s register operand is not st(i)" mnem
      in
      (match ops with
       | [] when pop_form -> emit_packed st (pack2 (0xde) (base + 1))
       | [ Reg a; Reg b ] ->
           let (ia, ib) = (st_idx a, st_idx b) in
           if pop_form then begin
             (* f<op>p st(i), st(0): DE base+i (sub/div reversed +8) *)
             if ib <> 0 then fail "%s st(i),st(j) with j<>0" mnem;
             let adj =
               if mnem = "fsubp" || mnem = "fdivp" then 8 else 0
             in
             emit_packed st (pack2 (0xde) (base + adj + ia))
           end else begin
             if ia <> 0 then fail "%s st(i),st(j) with i<>0" mnem;
             emit_packed st (pack2 (0xd8) (base + ib))
           end
       | [ (Mem m as rm) ] when not pop_form ->
           let ext =
             match mnem with
             | "fadd" -> 0 | "fmul" -> 1 | "fsub" -> 4 | _ -> 6
           in
           let opcode =
             match m.mwidth with
             | 32 -> 0xd8 | 64 -> 0xdc
             | _ -> fail "%s mem width %d" mnem m.mwidth
           in
           emit_rm st ~legacy ~w:false ~reg_idx:ext
             ~opcode:(pack1 (opcode)) ~rm ~imm_n:0 ~imm_v:0L ~force_rex:false
       | _ -> fail "unsupported %s shape" mnem)
  | _ -> fail "unsupported mnemonic %s" mnem

(* ---------- directives / items ---------- *)

let encode_directive st = function
  | D_intel_syntax -> ()
  | D_text ->
      st.cur <- ".text";
      st.cur_no_inst <- false;
      let s = get_section st ".text" in
      s.spresent <- true;
      st.cur_sec <- Some s
  | D_section name ->
      let s = get_section st name in
      s.spresent <- true;
      st.cur <- name;
      st.cur_no_inst <- (name = ".bss" || name = ".note.GNU-stack");
      st.cur_sec <- Some s
  | D_globl name -> Hashtbl.replace st.globals name ()
  | D_weak name -> Hashtbl.replace st.weaks name ()
  | D_type (name, ty) -> Hashtbl.replace st.types name ty
  | D_set (name, target) ->
      (match Hashtbl.find_opt st.aliases name with
       | Some prev when prev <> target ->
           fail "duplicate .set alias %s" name
       | Some _ -> ()
       | None ->
           Hashtbl.replace st.aliases name target;
           st.alias_order <- name :: st.alias_order)
  | D_p2align n ->
      let sec = cur_section st in
      sec.spresent <- true;
      let align = 1 lsl n in
      if align > sec.salign then sec.salign <- align;
      let len = sec.slen in
      let pad = (align - (len mod align)) mod align in
      st.seq <- st.seq + 1;
      st.aligns <-
        { asec = st.cur; astart = len; apad = pad; aalign = align;
          aseq = st.seq } :: st.aligns;
      if st.cur = ".bss" then sec.slen <- sec.slen + pad
      else begin
        let fill = if st.cur = ".text" then '\x90' else '\x00' in
        add_fill_char sec fill pad
      end
  | D_ascii bytes ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail ".ascii in %s section" st.cur;
      let sec = cur_section st in
      sec.spresent <- true;
      sec_add_string sec bytes
  | D_byte v ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail ".byte in %s section" st.cur;
      let sec = cur_section st in
      sec.spresent <- true;
      sec_add_char sec (Char.chr (v land 0xff))
  | D_quad_imm v ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail ".quad in %s section" st.cur;
      let sec = cur_section st in
      sec.spresent <- true;
      add_imm sec 8 v
  | D_quad_label label ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail ".quad label in %s section" st.cur;
      let sec = cur_section st in
      sec.spresent <- true;
      reference st label;
      let off = sec.slen in
      add_imm sec 8 0L;
      st.relocs <-
        { rsec = st.cur; roff = off; rtype = 1; rlabel = label;
          radd = 0L } :: st.relocs
  | D_data (size, vals) ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail "data directive in %s section" st.cur;
      let sec = cur_section st in
      sec.spresent <- true;
      List.iter
        (fun v ->
           check_imm_width (size * 8) v;
           add_imm sec size v)
        vals
  | D_zero n ->
      if st.cur = ".note.GNU-stack" then fail ".zero in .note.GNU-stack";
      let sec = cur_section st in
      sec.spresent <- true;
      (* NOBITS: advance length only, never materialise the
         zero bytes (whole-program heap arena is 256 MiB) *)
      if st.cur = ".bss" then sec.slen <- sec.slen + n
      else add_fill_char sec '\x00' n
  | D_align align ->
      let sec = cur_section st in
      sec.spresent <- true;
      if align > sec.salign then sec.salign <- align;
      let len = sec.slen in
      let pad = (align - (len mod align)) mod align in
      st.seq <- st.seq + 1;
      st.aligns <-
        { asec = st.cur; astart = len; apad = pad; aalign = align;
          aseq = st.seq } :: st.aligns;
      if st.cur = ".bss" then sec.slen <- sec.slen + pad
      else begin
        let fill = if st.cur = ".text" then '\x90' else '\x00' in
        add_fill_char sec fill pad
      end
  | D_fill (count, size, value) ->
      if st.cur = ".note.GNU-stack" || st.cur = ".bss" then
        fail ".fill in %s section" st.cur;
      if count < 0 || count > 16777216 || size < 1 || size > 8 then
        fail "bad .fill %d,%d" count size;
      let sec = cur_section st in
      sec.spresent <- true;
      add_fill_pattern sec count size value

let encode_item st = function
  | Label_def name ->
      let sec = cur_section st in
      sec.spresent <- true;
      (* single hash: no length growth = duplicate (the
         overwritten entry is unobservable, the unit falls
         back to as on this failure) *)
      let n0 = Hashtbl.length st.labels in
      Hashtbl.replace st.labels name (st.cur, sec.slen);
      if Hashtbl.length st.labels = n0 then
        fail "duplicate label %s" name;
      st.seq <- st.seq + 1;
      Hashtbl.replace st.label_seq name st.seq;
      (* .L labels never enter the symbol table; label_order
         exists only for symbol order, so do not cons them *)
      if not (is_local_label name) then
        st.label_order <- name :: st.label_order
  | Directive d -> encode_directive st d
  | Inst { mnem; prefix; ops; line } ->
      (try encode_inst st mnem prefix ops
       with Enc_fallback why ->
         st.reject_bucket <-
           Some ("encode/" ^ shape_of_inst mnem prefix ops);
         fail "line %d: %s (%s %s)" line why mnem
           (shape_of_inst mnem prefix ops))

(* ---------- ELF64 writer ---------- *)

type symbol = {
  sym_name : string;
  mutable sym_name_off : int; (* strtab offset, backfilled *)
  sym_info : int; (* bind lsl 4 lor type *)
  sym_shndx : int;
  sym_value : int64;
}

let type_code st name =
  match Hashtbl.find_opt st.types name with
  | None -> 0
  | Some ("@function" | "function") -> 2
  | Some ("@object" | "object") -> 1
  | Some ("@notype" | "notype") -> 0
  | Some other -> fail "unsupported .type %s for %s" other name

(* ---------- rel8 relaxation ---------- *)

(* Shrink same-section jmp (.L only; named jmp keeps PLT32 for
   interposition) and jcc to rel8 in .text, compacting the section
   and recomputing alignment padding.  A branch whose interval to
   its target contains an alignment point never shrinks: padding
   regrowth there could push the target away, while without one,
   shrinking other branches only moves branch and target closer
   (forward rel8 = old disp - shrink between them; backward
   rel8 = old disp + save + shrink between them), so decisions
   are monotone and a bounded number of rounds captures the
   first- and second-order wins.  Anything unexpected fails into
   the whole-unit as fallback, never a partial encode. *)
let relax_text st resolve_alias =
  if Sys.getenv_opt "SA_NO_REL8" = Some "1" then ()
  else
    match Hashtbl.find_opt st.sections ".text" with
    | None -> ()
    | Some sec ->
        let aligns =
          Array.of_list
            (List.filter (fun a -> a.asec = ".text") (List.rev st.aligns))
        in
        Array.sort
          (fun a b ->
             if a.astart <> b.astart then compare a.astart b.astart
             else compare a.aseq b.aseq)
          aligns;
        let na = Array.length aligns in
        (* first index with aligns.(i).astart >= x *)
        let align_lb x =
          let lo = ref 0 and hi = ref na in
          while !lo < !hi do
            let mid = (!lo + !hi) / 2 in
            if aligns.(mid).astart < x then lo := mid + 1 else hi := mid
          done;
          !lo
        in
        let zero_align_at x =
          let i = align_lb x in
          let rec go i =
            i < na && aligns.(i).astart = x
            && (aligns.(i).apad = 0 || go (i + 1))
          in
          go i
        in
        let align_between lo hi =
          (* an alignment pad overlapping (lo, hi), or a zero-pad
             alignment exactly at an endpoint (inserted padding
             would move only one side) *)
          if zero_align_at lo || zero_align_at hi then true
          else begin
            (* pads are disjoint and ordered, so ends increase;
               the first pad ending after lo is the only candidate
               that can overlap, later pads start even later *)
            let i = align_lb (lo + 1) in
            let cand =
              if i > 0 && aligns.(i - 1).astart + aligns.(i - 1).apad > lo
              then Some aligns.(i - 1)
              else if i < na then Some aligns.(i)
              else None
            in
            match cand with
            | Some a -> a.astart < hi && a.astart + a.apad > lo
            | None -> false
          end
        in
        let cands = ref [] in
        List.iter
          (fun fx ->
             if fx.fsec = ".text" && fx.fkind >= 1
                && (fx.fkind >= 2 || is_local_label fx.flabel)
             then
               match resolve_alias fx.flabel with
               | Some (".text", target) ->
                   let old_len = if fx.fkind = 1 then 5 else 6 in
                   if target >= fx.fstart + old_len || target <= fx.fstart
                   then
                     cands :=
                       (fx, target, old_len - 2) :: !cands
               | _ -> ())
          st.fixups;
        let cands = Array.of_list !cands in
        Array.sort (fun (a, _, _) (b, _, _) -> compare a.fstart b.fstart)
          cands;
        let nb = Array.length cands in
        if nb > 0 then begin
          let starts = Array.map (fun (fx, _, _) -> fx.fstart) cands in
          let start_lb x =
            let lo = ref 0 and hi = ref nb in
            while !lo < !hi do
              let mid = (!lo + !hi) / 2 in
              if starts.(mid) < x then lo := mid + 1 else hi := mid
            done;
            !lo
          in
          let blocked =
            Array.map
              (fun (fx, target, _) ->
                 align_between (min fx.fstart target)
                   (max fx.fstart target))
              cands
          in
          (* Per-candidate prefix indices and displacement are
             invariant across rounds (starts/targets never move
             until compaction), so resolve the two start_lb binary
             searches once here instead of per round: on a real
             5.3MB SLA unit rel8 cost +0.28s of the write stage,
             most of it repeated searching (muse 80384). *)
          let cand_lo = Array.make nb 0 in
          let cand_hi = Array.make nb 0 in
          let cand_fwd = Array.make nb false in
          let cand_disp = Array.make nb 0 in
          for i = 0 to nb - 1 do
            let (fx, target, save) = cands.(i) in
            let old_len = save + 2 in
            cand_disp.(i) <- target - (fx.fstart + old_len);
            if target >= fx.fstart + old_len then begin
              cand_fwd.(i) <- true;
              cand_lo.(i) <- start_lb (fx.fstart + 1);
              cand_hi.(i) <- start_lb target
            end else begin
              cand_lo.(i) <- start_lb target;
              cand_hi.(i) <- start_lb fx.fstart
            end
          done;
          let short = Array.make nb false in
          let prefix = Array.make (nb + 1) 0 in
          let rec rounds left =
            if left > 0 then begin
              for i = 0 to nb - 1 do
                let (_, _, save) = cands.(i) in
                prefix.(i + 1) <-
                  prefix.(i) + (if short.(i) then save else 0)
              done;
              let changed = ref false in
              for i = 0 to nb - 1 do
                if not short.(i) && not blocked.(i) then begin
                  let (_, _, save) = cands.(i) in
                  let between =
                    prefix.(cand_hi.(i)) - prefix.(cand_lo.(i))
                  in
                  let rel8 =
                    if cand_fwd.(i) then cand_disp.(i) - between
                    else cand_disp.(i) + save + between
                  in
                  if rel8 >= -128 && rel8 <= 127 then begin
                    short.(i) <- true;
                    changed := true
                  end
                end
              done;
              if !changed then rounds (left - 1)
            end
          in
          rounds 4;
          let nshort = ref 0 in
          Array.iter (fun b -> if b then incr nshort) short;
          if !nshort > 0 then begin
            for i = 0 to nb - 1 do
              if short.(i) then (let (fx, _, _) = cands.(i) in
                                 fx.fshort <- true)
            done;
            (* compaction events: shrunk branches and alignment
               pads, in offset order (align before branch at the
               same offset, aligns in emission order) *)
            let events = ref [] in
            Array.iter
              (fun a ->
                 events :=
                   (a.astart, a.apad, 0, a.aalign, a.aseq) :: !events)
              aligns;
            for i = 0 to nb - 1 do
              if short.(i) then begin
                let (fx, _, save) = cands.(i) in
                let opcode =
                  if fx.fkind = 1 then 0xeb else 0x70 + (fx.fkind - 2)
                in
                events :=
                  (fx.fstart, save + 2, 1, opcode, 0) :: !events
              end
            done;
            let events = Array.of_list !events in
            Array.sort
              (fun (s1, _, k1, _, q1) (s2, _, k2, _, q2) ->
                 if s1 <> s2 then compare s1 s2
                 else if k1 <> k2 then compare k1 k2
                 else compare q1 q2)
              events;
            let ne = Array.length events in
            let old = Bytes.sub_string sec.sbytes 0 sec.slen in
            let old_len = String.length old in
            (* Compaction into one preallocated Bytes: ~40k shrunk
               branches on a real unit made per-event Buffer calls
               a visible slice of rel8 compile cost (muse 80384).
               Capacity: output never exceeds old_len plus one
               alignment period per align event (pad < arg), and
               branch events only shrink. *)
            let align_slack = ref 0 in
            Array.iter
              (fun a -> align_slack := !align_slack + a.aalign)
              aligns;
            let out = Bytes.create (old_len + !align_slack) in
            let out_len = ref 0 in
            let enew_start = Array.make ne 0 in
            let enew_len = Array.make ne 0 in
            let pos = ref 0 in
            for i = 0 to ne - 1 do
              let (start, len, kind, arg, _) = events.(i) in
              if start < !pos || start + len > old_len then
                fail "internal: rel8 event overlap";
              let chunk = start - !pos in
              Bytes.blit_string old !pos out !out_len chunk;
              out_len := !out_len + chunk;
              enew_start.(i) <- !out_len;
              if kind = 1 then begin
                Bytes.set out !out_len (Char.chr arg);
                Bytes.set out (!out_len + 1) '\x00';
                out_len := !out_len + 2;
                enew_len.(i) <- 2
              end else begin
                let pad = (arg - (!out_len mod arg)) mod arg in
                Bytes.fill out !out_len pad '\x90';
                out_len := !out_len + pad;
                enew_len.(i) <- pad
              end;
              pos := start + len
            done;
            Bytes.blit_string old !pos out !out_len
              (old_len - !pos);
            out_len := !out_len + (old_len - !pos);
            (* offset remap: delta from events ending at or before
               x; inside a shrunk branch the rel field lands at
               new_start+1; a label at a zero-pad alignment point
               sits before or after the inserted pad by seq *)
            let edelta_prefix = Array.make (ne + 1) 0 in
            for i = 0 to ne - 1 do
              let (_, len, _, _, _) = events.(i) in
              edelta_prefix.(i + 1) <-
                edelta_prefix.(i) + (enew_len.(i) - len)
            done;
            let estarts =
              Array.map (fun (s, _, _, _, _) -> s) events
            in
            let map_offset ?label_seq x =
              (* last event with start <= x *)
              let lo = ref 0 and hi = ref ne in
              while !lo < !hi do
                let mid = (!lo + !hi) / 2 in
                if estarts.(mid) <= x then lo := mid + 1
                else hi := mid
              done;
              let i = !lo - 1 in
              if i >= 0 then begin
                let (s, len, kind, _, _) = events.(i) in
                if x > s && x < s + len then
                  if kind = 1 then enew_start.(i) + 1
                  else enew_start.(i) + min (x - s) enew_len.(i)
                else if x = s && len > 0 then begin
                  match label_seq with
                  | None -> enew_start.(i)
                  | Some lseq ->
                      let adj = ref 0 in
                      let j = ref (i - 1) in
                      while !j >= 0
                            && (let (s, _, _, _, _) = events.(!j) in
                                s = x) do
                        let (_, len, kind, _, q) = events.(!j) in
                        if kind = 0 && len = 0 && q > lseq then
                          adj := !adj + enew_len.(!j);
                        decr j
                      done;
                      enew_start.(i) - !adj
                end
                else begin
                  (* events up to i end at or before x, except a
                     zero-pad align starting at x counts only for
                     labels defined after it *)
                  let r = x + edelta_prefix.(i + 1) in
                  match label_seq with
                  | None -> r
                  | Some lseq ->
                      let adj = ref 0 in
                      let j = ref i in
                      while !j >= 0
                            && (let (s, _, _, _, _) = events.(!j) in
                                s = x) do
                        let (_, len, kind, _, q) = events.(!j) in
                        if kind = 0 && len = 0 && q > lseq then
                          adj := !adj + enew_len.(!j);
                        decr j
                      done;
                      r - !adj
                end
              end else x
            in
            let text_labels = ref [] in
            Hashtbl.iter
              (fun name (lsec, off) ->
                 if lsec = ".text" then
                   text_labels := (name, off) :: !text_labels)
              st.labels;
            List.iter
              (fun (name, off) ->
                 let lseq =
                   match Hashtbl.find_opt st.label_seq name with
                   | Some q -> q | None -> max_int
                 in
                 Hashtbl.replace st.labels name
                   (".text", map_offset ~label_seq:lseq off))
              !text_labels;
            List.iter
              (fun r ->
                 if r.rsec = ".text" then r.roff <- map_offset r.roff)
              st.relocs;
            List.iter
              (fun fx ->
                 if fx.fsec = ".text" then begin
                   fx.foff <- map_offset fx.foff;
                   fx.fstart <- map_offset fx.fstart
                 end)
              st.fixups;
            sec.slen <- 0;
            sec_add_subbytes sec out 0 !out_len
          end
        end

let build_elf st =
  (* resolve aliases to (section, offset) or undefined.
     Labels/aliases are frozen once build_elf runs (only
     referenced/sections still mutate), so resolution is a pure
     function of the name and memoised: fixups, reloc targets
     and mk_symbol otherwise re-walk the same chains and
     re-hash the same names per relocation.  Only the entry
     name is stored, after the walk completes, so a cyclic
     chain still fails on every attempt exactly as before. *)
  let resolve_memo = Hashtbl.create (max 256 (min 262144 (List.length st.fixups))) in
  let resolve_alias _seen name =
    match Hashtbl.find_opt resolve_memo name with
    | Some loc -> loc
    | None ->
        let rec walk seen name =
          if List.mem name seen then fail "cyclic .set alias %s" name;
          match Hashtbl.find_opt st.labels name with
          | Some loc -> Some loc
          | None ->
              (match Hashtbl.find_opt st.aliases name with
               | Some target -> walk (name :: seen) target
               | None -> None)
        in
        let loc = walk [] name in
        Hashtbl.replace resolve_memo name loc;
        loc
  in
  List.iter
    (fun name ->
       if Hashtbl.mem st.labels name then
         fail ".set alias %s also defined as label" name;
       (* as drops an alias to an undefined symbol and retargets
          relocations; that is a different link semantics, so
          fall back instead of emitting a global undefined alias *)
       if resolve_alias [] name = None then
         fail "alias to undefined symbol %s" name)
    st.alias_order;
  Hashtbl.iter
    (fun name _ ->
       if not (Hashtbl.mem st.labels name)
          && not (Hashtbl.mem st.aliases name)
          && not (Hashtbl.mem st.globals name)
          && not (Hashtbl.mem st.referenced name)
       then fail "type-only symbol %s" name)
    st.types;
  (* materialise the always-present sections before snapshotting *)
  List.iter (fun name -> ignore (get_section st name))
    [ ".text"; ".data"; ".bss" ];
  relax_text st (resolve_alias []);
  (* relaxation remapped label offsets; memoized resolutions
     from before it (including relax_text's own candidate scan)
     hold pre-relax offsets and must not be reused *)
  Hashtbl.clear resolve_memo;
  (* Branch fixups -> direct patch or relocation.  Direct
     patches are only recorded here and applied to the output
     bytes after layout, so section payloads are copied exactly
     once (Buffer.blit into out) instead of Buffer.contents
     snapshot plus blit.  Fixup relocs collected separately:
     iterating st.fixups (reverse emission order) and consing
     yields emission order, roff ascending per section. *)
  let fixup_relocs = ref [] in
  let patches = ref [] in
  List.iter
    (fun fx ->
       let target = resolve_alias [] fx.flabel in
       match target with
       | Some (tsec, toff)
         when tsec = fx.fsec
              && (not fx.fplt || is_local_label fx.flabel) ->
           let width = if fx.fshort then 1 else 4 in
           let rel = toff - (fx.foff + width) in
           if fx.fshort && (rel < -128 || rel > 127) then
             fail "internal: rel8 out of range %d" rel;
           patches := (fx.fsec, fx.foff, rel, width) :: !patches
       | _ ->
           if is_local_label fx.flabel && target = None then
             fail "undefined local label %s" fx.flabel;
           reference st fx.flabel;
           fixup_relocs :=
             { rsec = fx.fsec; roff = fx.foff;
               rtype = (if fx.fplt then 4 else 2);
               rlabel = fx.flabel; radd = -4L } :: !fixup_relocs)
    st.fixups;
  (* content sections in as-like order *)
  let preferred =
    [ ".text"; ".data"; ".bss"; ".rodata"; ".data.rel.ro";
      ".note.GNU-stack" ]
  in
  let content_names =
    List.filter
      (fun name ->
         match Hashtbl.find_opt st.sections name with
         | Some s -> s.spresent || name = ".text" || name = ".data"
                     || name = ".bss"
         | None -> name = ".text" || name = ".data" || name = ".bss")
      preferred
  in
  List.iter (fun name -> ignore (get_section st name)) content_names;
  (* decide which relocations use a section symbol; returns
     (addend, section-symbol section if any, symbol-index cell).
     Classification is a pure function of rlabel (globals and
     aliases are frozen here), so memoise it per label:
     repeated calls to the same extern or local otherwise redo
     the alias walk, two membership probes and the section-key
     concatenation per relocation.  The index cell is shared
     per symbol key (a name, or "\x00sec:<section>" for a
     section symbol) and backfilled once the symbol table
     exists, so the rela write loop reads an int instead of
     hashing the key per relocation. *)
  let needed_section_syms = ref [] in
  let reloc_target_memo = Hashtbl.create (max 256 (min 16384 (List.length st.relocs + List.length !fixup_relocs))) in
  let key_cells = Hashtbl.create (max 256 (min 16384 (List.length st.relocs + List.length !fixup_relocs))) in
  let cell_of_key key =
    match Hashtbl.find_opt key_cells key with
    | Some cell -> cell
    | None ->
        let cell = ref (-1) in
        Hashtbl.replace key_cells key cell;
        cell
  in
  let reloc_target r =
    let (delta, sec_opt, cell) =
      match Hashtbl.find_opt reloc_target_memo r.rlabel with
      | Some v -> v
      | None ->
          let v =
            match resolve_alias [] r.rlabel with
            | Some (tsec, toff)
              when not (Hashtbl.mem st.globals r.rlabel)
                   && not (Hashtbl.mem st.weaks r.rlabel)
                   && not (Hashtbl.mem st.aliases r.rlabel) ->
                (* first scan of this label is the first scan that
                   can register tsec via it, so registering here
                   (memo miss) keeps first-seen order while the
                   List.mem runs once per distinct label, not per
                   relocation *)
                if not (List.mem tsec !needed_section_syms) then
                  needed_section_syms := tsec :: !needed_section_syms;
                (Int64.of_int toff, Some tsec,
                 cell_of_key ("\x00sec:" ^ tsec))
            | _ -> (0L, None, cell_of_key r.rlabel)
          in
          Hashtbl.replace reloc_target_memo r.rlabel v;
          v
    in
    (Int64.add r.radd delta, sec_opt, cell)
  in
  (* Relocations bucketed by section, each target resolved once
     and carried with the entry.  No sort: section buffers only
     append, so roff is monotone per section in emission order.
     Two ascending streams per section -- fixup relocs (emission
     order) and direct relocs (st.relocs is reverse emission, so
     consing into the bucket restores ascending order) -- are
     merged linearly.  Scan order (fixup stream, then direct
     stream in st.relocs order) is exactly the old combined
     list order, so needed_section_syms first-seen order and
     the old stable-sort tie order (fixup before direct on
     equal roff, via <= in the merge) are preserved. *)
  let relocs_by_sec_tbl = Hashtbl.create 8 in
  let last_bucket = ref ("", (ref [], ref [], ref 0)) in
  let bucket_of rsec =
    if fst !last_bucket = rsec then snd !last_bucket
    else begin
      let bc =
        match Hashtbl.find_opt relocs_by_sec_tbl rsec with
        | Some bc -> bc
        | None ->
            let bc = (ref [], ref [], ref 0) in
            Hashtbl.replace relocs_by_sec_tbl rsec bc;
            bc
      in
      last_bucket := (rsec, bc);
      bc
    end
  in
  let scan is_fixup r =
    let (add, _sec_opt, cell) = reloc_target r in
    let (fbucket, dbucket, count) = bucket_of r.rsec in
    incr count;
    if is_fixup then fbucket := (r, cell, add) :: !fbucket
    else dbucket := (r, cell, add) :: !dbucket
  in
  List.iter (scan true) !fixup_relocs;
  List.iter (scan false) st.relocs;
  let needed_section_syms = !needed_section_syms in
  (* No merged intermediate list: the two bucket streams are
     merged at rela write time, straight into the output bytes
     (compile perf).  fbucket was consed in ascending order so
     it is descending and is reversed at write time; dbucket
     was consed from reverse-emission st.relocs and is already
     ascending.  Tie order (fixup before direct on equal roff,
     via <=) is preserved in the write loop. *)
  let reloc_count_by_sec name =
    match Hashtbl.find_opt relocs_by_sec_tbl name with
    | Some (_f, _rs, count) -> !count
    | None -> 0
  in
  (* final section list: content + its .rela, then symtab/strtab/shstrtab *)
  let final_names = ref [] in
  List.iter
    (fun name ->
       final_names := name :: !final_names;
       if reloc_count_by_sec name > 0 then
         final_names := (".rela" ^ name) :: !final_names)
    content_names;
  let final_names =
    List.rev !final_names @ [ ".symtab"; ".strtab"; ".shstrtab" ]
  in
  let sec_index_tbl = Hashtbl.create 16 in
  List.iteri
    (fun i name -> Hashtbl.replace sec_index_tbl name (i + 1))
    final_names;
  let sec_index name =
    match Hashtbl.find_opt sec_index_tbl name with
    | Some i -> i
    | None -> fail "internal: unknown section %s" name
  in
  (* symbol table: locals first, then globals/undefined *)
  let is_global name =
    Hashtbl.mem st.globals name
    || Hashtbl.mem st.weaks name
    || (not (Hashtbl.mem st.labels name)
        && not (Hashtbl.mem st.aliases name)
        && Hashtbl.mem st.referenced name)
  in
  (* One pass over the four name sources in the old all_names
     order (defined, aliases, undefined, globals fold): dedup
     first-wins and classify local/global exactly once per name,
     instead of concatenating four lists and re-running is_global
     in two filters plus mk_symbol.  Both halves keep source
     order, so symbol indices are unchanged. *)
  let (local_names, global_names, n_local, n_global) =
    let seen = Hashtbl.create (max 256 (min 16384 (List.length st.label_order))) in
    let locals = ref [] and globals = ref [] in
    let n_local = ref 0 and n_global = ref 0 in
    let add name =
      if not (Hashtbl.mem seen name) then begin
        Hashtbl.replace seen name ();
        if is_global name then begin
          globals := name :: !globals; incr n_global
        end else begin
          locals := name :: !locals; incr n_local
        end
      end
    in
    List.iter
      (fun n -> if not (is_local_label n) then add n)
      (List.rev st.label_order);
    List.iter add (List.rev st.alias_order);
    List.iter
      (fun n ->
         if not (Hashtbl.mem st.labels n)
            && not (Hashtbl.mem st.aliases n)
         then add n)
      (List.rev st.ref_order);
    List.iter add (Hashtbl.fold (fun n () acc -> n :: acc) st.globals []);
    List.iter add (Hashtbl.fold (fun n () acc -> n :: acc) st.weaks []);
    (List.rev !locals, List.rev !globals, !n_local, !n_global)
  in
  let mk_symbol bind name =
    let ty =
      match type_code st name with
      | 0 ->
          (match Hashtbl.find_opt st.aliases name with
           | Some target -> type_code st target
           | None -> 0)
      | t -> t
    in
    match resolve_alias [] name with
    | Some (sec, off) ->
        { sym_name = name; sym_name_off = 0; sym_info = (bind lsl 4) lor ty;
          sym_shndx = sec_index sec; sym_value = Int64.of_int off }
    | None ->
        { sym_name = name; sym_name_off = 0; sym_info = (bind lsl 4) lor ty;
          sym_shndx = 0; sym_value = 0L }
  in
  let section_syms =
    List.map
      (fun sec ->
         { sym_name = sec; sym_name_off = 0; sym_info = 3 (* LOCAL SECTION *);
           sym_shndx = sec_index sec; sym_value = 0L })
      needed_section_syms
  in
  let n_section_syms = List.length section_syms in
  let n_symbols = 1 + n_local + n_section_syms + n_global in
  let symbols =
    { sym_name = ""; sym_name_off = 0; sym_info = 0; sym_shndx = 0; sym_value = 0L }
    :: List.map (mk_symbol 0) local_names
    @ section_syms
    @ List.map
        (fun n -> mk_symbol (if Hashtbl.mem st.weaks n then 2 else 1) n)
        global_names
  in
  let first_global = 1 + n_local + n_section_syms in
  (* backfill the shared index cells carried by reloc entries:
     walk symbols once probing key_cells directly (first-wins
     via the -1 sentinel), instead of building a second
     name->index table; then verify every cell was filled *)
  List.iteri
    (fun i s ->
       let k =
         if s.sym_info = 3 then "\x00sec:" ^ s.sym_name else s.sym_name
       in
       match Hashtbl.find_opt key_cells k with
       | Some cell -> if !cell < 0 then cell := i
       | None -> ())
    symbols;
  Hashtbl.iter
    (fun key cell ->
       if !cell < 0 then
         fail "internal: relocation symbol %s missing" key)
    key_cells;
  (* string tables *)
  let build_strtab iter_names =
    let buf = Buffer.create 256 in
    Buffer.add_char buf '\x00';
    let offsets = Hashtbl.create 64 in
    iter_names
      (fun n ->
         if n <> "" && not (Hashtbl.mem offsets n) then begin
           Hashtbl.replace offsets n (Buffer.length buf);
           Buffer.add_string buf n;
           Buffer.add_char buf '\x00'
         end);
    (Buffer.contents buf,
     fun n -> if n = "" then 0 else Hashtbl.find offsets n)
  in
  let (strtab, str_off) =
    build_strtab (fun f -> List.iter (fun s -> f s.sym_name) symbols)
  in
  List.iter (fun s -> s.sym_name_off <- str_off s.sym_name) symbols;
  let (shstrtab, shstr_off) =
    build_strtab (fun f -> f ""; List.iter f final_names)
  in
  let n_final = List.length final_names in
  (* Single-pass layout/write: section sizes are known before any
     payload byte is written (content lengths, 24B rela/symtab
     entries, strtab lengths), so offsets and shoff are computed
     first, the ELF header is written first with final values, and
     each payload is generated straight into the output buffer.
     No payload strings, no placeholder header patch, no final
     body copies; output bytes are identical to the old form. *)
  let is_rela name =
    String.length name > 6 && String.sub name 0 6 = ".rela."
  in
  let rela_target name = String.sub name 5 (String.length name - 5) in
  let align_of name =
    if name = ".symtab" || is_rela name then 8
    else if name = ".strtab" || name = ".shstrtab" then 1
    else (get_section st name).salign
  in
  let size_of name =
    if name = ".symtab" then 24 * n_symbols
    else if name = ".strtab" then String.length strtab
    else if name = ".shstrtab" then String.length shstrtab
    else if is_rela name then 24 * reloc_count_by_sec (rela_target name)
    else (get_section st name).slen
  in
  let type_of name =
    if name = ".symtab" then 2
    else if name = ".strtab" || name = ".shstrtab" then 3
    else if is_rela name then 4
    else fst (section_props name)
  in
  let align_up len align = len + ((align - (len mod align)) mod align) in
  let sec_offsets = Hashtbl.create 16 in
  let end_off =
    List.fold_left
      (fun len name ->
         let off = align_up len (align_of name) in
         Hashtbl.replace sec_offsets name off;
         if type_of name = 8 (* NOBITS *) then off
         else off + size_of name)
      64 final_names
  in
  let shoff = align_up end_off 8 in
  let total = shoff + 64 * (1 + n_final) in
  (* Bytes cursor over the exact total (compile perf): Buffer
     add_char per byte plus a final contents copy allocated the
     whole .o twice.  Zero fill makes pad free; cursor must land
     exactly on total or we fail into the as fallback. *)
  let out = Bytes.make total '\x00' in
  let cur = ref 0 in
  let put n v =
    (match n with
     | 2 -> Bytes.set_int16_le out !cur (Int64.to_int v)
     | 4 -> Bytes.set_int32_le out !cur (Int64.to_int32 v)
     | 8 -> Bytes.set_int64_le out !cur v
     | _ -> fail "internal: bad put width");
    cur := !cur + n
  in
  let add_string s =
    let len = String.length s in
    Bytes.blit_string s 0 out !cur len; cur := !cur + len
  in
  let add_section sec =
    Bytes.blit sec.sbytes 0 out !cur sec.slen;
    cur := !cur + sec.slen
  in
  let pad_to align = cur := align_up !cur align in
  (* ELF header, final values *)
  add_string "\x7fELF\x02\x01\x01\x00";
  cur := !cur + 8;
  put 2 1L; (* ET_REL *)
  put 2 62L; (* EM_X86_64 *)
  put 4 1L;
  put 8 0L; (* entry *)
  put 8 0L; (* phoff *)
  put 8 (Int64.of_int shoff);
  put 4 0L; (* flags *)
  put 2 64L; (* ehsize *)
  put 2 0L; (* phentsize *)
  put 2 0L; (* phnum *)
  put 2 64L; (* shentsize *)
  put 2 (Int64.of_int (1 + n_final));
  put 2 (Int64.of_int (sec_index ".shstrtab"));
  (* payloads in final_names order, generated in place *)
  List.iter
    (fun name ->
       pad_to (align_of name);
       if name = ".symtab" then
         List.iter
           (fun s ->
              (* explicit offsets, one cursor step per entry;
                 visibility and st_size ride the zero fill *)
              Bytes.set_int32_le out !cur (Int32.of_int s.sym_name_off);
              Bytes.set_int32_le out (!cur + 4)
                (Int32.of_int (s.sym_info lor (s.sym_shndx lsl 16)));
              Bytes.set_int64_le out (!cur + 8) s.sym_value;
              cur := !cur + 24)
           symbols
       else if name = ".strtab" then add_string strtab
       else if name = ".shstrtab" then add_string shstrtab
       else if is_rela name then begin
         let write_entry (r, cell, add) =
           (* r_offset high half rides the zero fill (roff is
              a section offset, < 2^31); r_info split into
              type/sym halves avoids Int64 boxing per reloc *)
           Bytes.set_int32_le out !cur (Int32.of_int r.roff);
           Bytes.set_int32_le out (!cur + 8) (Int32.of_int r.rtype);
           Bytes.set_int32_le out (!cur + 12) (Int32.of_int !cell);
           Bytes.set_int64_le out (!cur + 16) add;
           cur := !cur + 24
         in
         match Hashtbl.find_opt relocs_by_sec_tbl (rela_target name) with
         | None -> ()
         | Some (fbucket, dbucket, _count) ->
             let rec go fx dr =
               match (fx, dr) with
               | [], [] -> ()
               | [], d :: dr -> write_entry d; go [] dr
               | f :: fx, [] -> write_entry f; go fx []
               | ((fa, _, _) as f) :: fx', ((da, _, _) as d) :: dr' ->
                   if fa.roff <= da.roff then begin
                     write_entry f; go fx' dr
                   end else begin
                     write_entry d; go fx dr'
                   end
             in
             go (List.rev !fbucket) !dbucket
       end
       else if type_of name <> 8 (* not NOBITS *) then
         add_section (get_section st name))
    final_names;
  (* apply recorded branch patches in place; sections that did
     not make final_names or are NOBITS had their patch land in
     a discarded snapshot before, so skip those here too *)
  List.iter
    (fun (fsec, foff, rel, width) ->
       match Hashtbl.find_opt sec_offsets fsec with
       | Some off when fst (section_props fsec) <> 8 ->
           if width = 1 then
             Bytes.set_int8 out (off + foff) rel
           else
             Bytes.set_int32_le out (off + foff) (Int32.of_int rel)
       | _ -> ())
    !patches;
  pad_to 8;
  let write_shdr ~name_off ~ty ~flags ~off ~size ~link ~info ~align
      ~entsize =
    put 4 (Int64.of_int name_off);
    put 4 (Int64.of_int ty);
    put 8 (Int64.of_int flags);
    put 8 0L; (* addr *)
    put 8 (Int64.of_int off);
    put 8 (Int64.of_int size);
    put 4 (Int64.of_int link);
    put 4 (Int64.of_int info);
    put 8 (Int64.of_int align);
    put 8 (Int64.of_int entsize)
  in
  write_shdr ~name_off:0 ~ty:0 ~flags:0 ~off:0 ~size:0 ~link:0 ~info:0
    ~align:0 ~entsize:0;
  List.iter
    (fun name ->
       let off = Hashtbl.find sec_offsets name in
       if name = ".symtab" then
         write_shdr ~name_off:(shstr_off name) ~ty:2 ~flags:0 ~off
           ~size:(size_of name)
           ~link:(sec_index ".strtab") ~info:first_global ~align:8
           ~entsize:24
       else if name = ".strtab" || name = ".shstrtab" then
         write_shdr ~name_off:(shstr_off name) ~ty:3 ~flags:0 ~off
           ~size:(size_of name) ~link:0 ~info:0 ~align:1
           ~entsize:0
       else if is_rela name then
         write_shdr ~name_off:(shstr_off name) ~ty:4 ~flags:0x40 ~off
           ~size:(size_of name)
           ~link:(sec_index ".symtab")
           ~info:(sec_index (rela_target name))
           ~align:8 ~entsize:24
       else begin
         let (ty, flags) = section_props name in
         write_shdr ~name_off:(shstr_off name) ~ty ~flags ~off
           ~size:(size_of name)
           ~link:0 ~info:0 ~align:(align_of name) ~entsize:0
       end)
    final_names;
  if !cur <> total then fail "internal: elf cursor mismatch";
  Bytes.unsafe_to_string out

(* Structured reject for fallback bucket aggregation: stage is
   parse/encode/internal, bucket is a bounded-cardinality key
   (shape, mnemonic or directive -- never a label/immediate),
   why is the human-readable detail.  Internal encoder bugs get
   their own stage so acceptance can require that bucket to be
   empty instead of hiding inside shape buckets. *)
type reject = {
  rj_stage : string;
  rj_bucket : string;
  rj_why : string;
}

let bucket_of_encode_why why =
  let has_prefix p =
    String.length why >= String.length p
    && String.sub why 0 (String.length p) = p
  in
  if has_prefix "internal:" then "internal"
  else if has_prefix "alias to undefined" then "encode/alias_undefined"
  else if has_prefix "type-only symbol" then "encode/type_only_symbol"
  else if has_prefix "duplicate label" then "encode/duplicate_label"
  else if has_prefix "unsupported section" then "encode/unsupported_section"
  else if has_prefix "unsupported .type" then "encode/unsupported_type"
  else if has_prefix "undefined local label" then
    "encode/undefined_local_label"
  else if has_prefix "cyclic .set" then "encode/cyclic_set_alias"
  else if has_prefix "duplicate .set" then "encode/duplicate_set_alias"
  else "encode/other"

let bucket_of_parse_why why =
  let strip_prefix p =
    let n = String.length p in
    if String.length why > n && String.sub why 0 n = p then
      Some (String.sub why n (String.length why - n))
    else None
  in
  (* bucket keys are bounded: an arbitrary identifier token only
     enters the bucket when short and plain, else other *)
  let bounded tok =
    String.length tok <= 24
    && String.for_all
         (fun c ->
            (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
            || c = '.' || c = '_' || c = '-')
         tok
  in
  match strip_prefix "unknown mnemonic " with
  | Some m ->
      if bounded m then "parse/unknown_mnemonic/" ^ m
      else "parse/unknown_mnemonic/other"
  | None ->
      (match strip_prefix "unknown directive " with
       | Some d ->
           if bounded d then "parse/unknown_directive/" ^ d
           else "parse/unknown_directive/other"
       | None ->
           if strip_prefix "unknown operand" <> None then
             "parse/unknown_operand"
           else
             "parse/"
             ^ String.map (fun c -> if c = ' ' then '_' else c) why)

let new_state ?(src_len = 0) () =
  (* presize from source length: labels run ~1 per 350 src
     bytes and .text ~src/4 on corpus units; growing the
     label table from 256 rehashes every key per doubling *)
  { sections = Hashtbl.create 8; sec_order = []; cur = ".text";
    cur_sec = None; cur_no_inst = false;
    text_hint = min 8388608 (src_len / 4);
    labels = Hashtbl.create (max 256 (min 524288 (src_len / 256)));
    label_order = [];
    globals = Hashtbl.create 64; weaks = Hashtbl.create 64;
    types = Hashtbl.create 64;
    aliases = Hashtbl.create 64; alias_order = [];
    relocs = []; fixups = []; aligns = [];
    label_seq = Hashtbl.create 256; seq = 0;
    referenced = Hashtbl.create 256; ref_order = [];
    reject_bucket = None;
    rm_scratch = Bytes.create 32; rm_len = 0;
    rm_rex_b = false; rm_rex_x = false; rm_force_rex = false;
    rm_reloc_off = -1; rm_reloc_ty = 0; rm_reloc_label = "";
    rm_reloc_add = 0L }

let encode_reject st why =
  let bucket =
    match st.reject_bucket with
    | Some b -> b
    | None -> bucket_of_encode_why why
  in
  { rj_stage = (if bucket = "internal" then "internal" else "encode");
    rj_bucket = bucket; rj_why = why }

let finish_state st =
  try Ok (build_elf st)
  with
  | Enc_fallback why -> Error (encode_reject st why)
  | exn ->
      Error
        { rj_stage = "internal"; rj_bucket = "internal";
          rj_why = "encoder internal: " ^ Printexc.to_string exn }

let encode_classified (items : item list) : (string, reject) result =
  let st = new_state () in
  try
    ignore (get_section st ".text");
    List.iter (encode_item st) items;
    finish_state st
  with
  | Enc_fallback why -> Error (encode_reject st why)
  | exn ->
      Error
        { rj_stage = "internal"; rj_bucket = "internal";
          rj_why = "encoder internal: " ^ Printexc.to_string exn }

let encode (items : item list) : (string, string) result =
  match encode_classified items with
  | Ok bytes -> Ok bytes
  | Error rj -> Error rj.rj_why

let encode_string_classified (src : string) : (string, reject) result =
  (* Streaming parse->encode fusion: items are encoded as parsed,
     so no whole-unit item list is built or retained.  Reject
     precedence is source order: the first parse or encode reject
     in the text wins (previously a parse reject anywhere beat an
     earlier encode reject); build_elf rejects still come last.
     Either way the unit falls back to as and is not cached; only
     the reject bucket attribution follows the first failure.
     Fallback guarantee: neither stage may escape as an exception
     (a crash would skip the as fallback and the batch summary);
     any surprise is an internal reject, counted separately. *)
  let st = new_state ~src_len:(String.length src) () in
  let parse_result =
    try
      ignore (get_section st ".text");
      (match parse_fold (fun () item -> encode_item st item) () src with
       | Ok () -> Ok ()
       | Error fb -> Error (`Parse fb))
    with
    | Enc_fallback why -> Error (`Encode why)
    | exn -> Error (`Internal exn)
  in
  match parse_result with
  | Ok () -> finish_state st
  | Error (`Encode why) -> Error (encode_reject st why)
  | Error (`Internal exn) ->
      Error
        { rj_stage = "internal"; rj_bucket = "internal";
          rj_why = "encoder internal: " ^ Printexc.to_string exn }
  | Error (`Parse fb) ->
      Error
        { rj_stage =
            (if String.length fb.fb_why >= 9
                && String.sub fb.fb_why 0 9 = "internal:"
             then "internal" else "parse");
          rj_bucket =
            (if String.length fb.fb_why >= 9
                && String.sub fb.fb_why 0 9 = "internal:"
             then "internal" else bucket_of_parse_why fb.fb_why);
          rj_why =
            Printf.sprintf "parse fallback line %d: %s (%s)" fb.fb_line
              fb.fb_why fb.fb_text }

let encode_string (src : string) : (string, string) result =
  match encode_string_classified src with
  | Ok bytes -> Ok bytes
  | Error rj -> Error rj.rj_why
