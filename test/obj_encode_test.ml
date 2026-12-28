(* Regression tests for the direct .o parser/encoder
   (Obj_parse / Obj_encode).  Standalone: run
   ./_build/default/test/obj_encode_test.exe *)

let failures = ref 0

let check name cond =
  if cond then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s\n%!" name
  end

let ascii_bytes src =
  match Obj_parse.parse src with
  | Error fb -> Error fb.Obj_parse.fb_why
  | Ok items ->
      let rec go = function
        | [] -> Error "no .ascii found"
        | Obj_parse.Directive (Obj_parse.D_ascii b) :: _ -> Ok b
        | _ :: r -> go r
      in
      go items

let () =
  (* strip_comment escaped-quote defect (muse relay 66463):
     an escaped quote inside .ascii must not end the string,
     so a following # is data, not a comment start. *)
  check "ascii escaped quote then hash"
    (ascii_bytes "    .ascii \"a\\\"#b\"\n" = Ok "a\"#b");
  check "ascii escaped backslash then hash inside"
    (ascii_bytes "    .ascii \"a\\\\#b\"\n" = Ok "a\\#b");
  check "ascii hash only"
    (ascii_bytes "    .ascii \"#not comment\"\n" = Ok "#not comment");
  check "ascii then real comment"
    (ascii_bytes "    .ascii \"x\" # comment\n" = Ok "x");
  check "ascii trailing escaped backslash then comment"
    (ascii_bytes "    .ascii \"a\\\\\" # comment\n" = Ok "a\\");
  check "ascii octal escape then hash"
    (ascii_bytes "    .ascii \"a\\012#b\"\n" = Ok "a\n#b");
  (* whole-unit fallback: unknown shape is Error, never partial *)
  check "unknown mnemonic falls back"
    (match
       Obj_encode.encode_string
         ".intel_syntax noprefix\n.text\nh:\n    vaddpd ymm0, ymm1, ymm2\n"
     with
     | Error _ -> true
     | Ok _ -> false);
  (* minimal direct encode produces an ELF relocatable *)
  check "minimal encode is ELF"
    (match
       Obj_encode.encode_string
         (".intel_syntax noprefix\n.text\n.globl f\nf:\n"
          ^ "    lea rax, [rip + msg]\n    ret\n"
          ^ "    .section .rodata\nmsg:\n    .ascii \"a\\\"#b\"\n"
          ^ "    .section .note.GNU-stack,\"\",@progbits\n")
     with
     | Ok bytes ->
         String.length bytes > 64
         && String.sub bytes 0 4 = "\x7fELF"
     | Error _ -> false);
  (* strict slice fast path: common shapes parse identically to
     the generic parser (mem scale/disp, rip label, width ptr,
     hex/negative imm, label+inst on one line, trailing comment
     and unknown operand still take the generic path) *)
  let encodes src =
    match Obj_encode.encode_string src with Ok _ -> true | Error _ -> false
  in
  let hdr = ".intel_syntax noprefix\n.text\n.globl f\nf:\n" in
  check "fast mem scale and disp"
    (encodes (hdr ^ "    lea rax, [rbx + rcx*4 - 32]\n    ret\n"));
  check "fast width ptr mem"
    (encodes (hdr ^ "    mov qword ptr [rbp-8], rax\n"
              ^ "    mov eax, dword ptr [rbp+16]\n    ret\n"));
  check "fast hex and negative imm"
    (encodes (hdr ^ "    mov rax, 0x1234\n    add rax, -7\n    ret\n"));
  check "fast label and inst same line"
    (encodes (hdr ^ ".Lf_loop: add rax, 1\n    jmp .Lf_loop\n"));
  check "fast trailing comment generic path"
    (encodes (hdr ^ "    mov rax, 1 # set one\n    ret\n"));
  check "unknown operand falls back"
    (not (encodes (hdr ^ "    mov rax, [rbp + ]\n    ret\n")));
  check "bad mem term falls back"
    (not (encodes (hdr ^ "    mov rax, [rbp * 3]\n    ret\n")));
  (* structured reject buckets: bounded keys, internal separate *)
  let bucket src =
    match Obj_encode.encode_string_classified src with
    | Ok _ -> "ok"
    | Error rj -> rj.Obj_encode.rj_bucket
  in
  check "reject bucket unknown mnemonic"
    (bucket (hdr ^ "    vaddpd ymm0, ymm1, ymm2\n")
     = "parse/unknown_mnemonic/vaddpd");
  check "reject bucket unknown operand drops identifier"
    (bucket (hdr ^ "    mov rax, [rbp + ]\n")
     = "parse/unknown_operand"
     || bucket (hdr ^ "    mov rax, [rbp + ]\n")
        = "parse/empty_term_in_mem_operand");
  check "reject bucket encode shape"
    (bucket (hdr ^ "    mov rax, xmm0\n") = "encode/mov:r64,xmm");
  check "reject bucket duplicate label"
    (bucket (hdr ^ "f:\n    ret\n") = "encode/duplicate_label");
  (* streaming fusion reject precedence is source order: an early
     encode reject beats a later parse reject, and vice versa *)
  check "streaming early encode reject wins"
    (bucket (hdr ^ "f:\n    vaddpd ymm0, ymm1, ymm2\n")
     = "encode/duplicate_label");
  check "streaming early parse reject wins"
    (bucket (hdr ^ "    vaddpd ymm0, ymm1, ymm2\nf:\n")
     = "parse/unknown_mnemonic/vaddpd");
  (* silent-misencode guards: forms as rejects or treats
     differently must fall back, never direct-encode *)
  check "pause with operand falls back"
    (not (encodes (hdr ^ "    pause rax\n    ret\n")));
  check "section flags fall back"
    (not (encodes (hdr ^ "    ret\n    .section .rodata,\"aw\",@progbits\nmsg:\n    .byte 1\n")));
  check "bss byte falls back"
    (not (encodes (hdr ^ "    ret\n    .section .bss\nx:\n    .byte 1\n")));
  check "bss quad imm falls back"
    (not (encodes (hdr ^ "    ret\n    .section .bss\nx:\n    .quad 1\n")));
  check "byte out of range falls back"
    (not (encodes (hdr ^ "    ret\n    .section .rodata\nmsg:\n    .byte 256\n")));
  check "alias to undefined falls back"
    (bucket (hdr ^ "    call g\n    ret\n    .globl g\n    .set g, ext\n")
     = "encode/alias_undefined");
  check "type-only symbol falls back"
    (bucket (hdr ^ "    ret\n    .type ghost, @function\n")
     = "encode/type_only_symbol");
  check "long unknown mnemonic bucket bounded"
    (bucket (hdr ^ "    vaddpdxxxxxxxxxxxxxxxxxxxxxxxxxxxx ymm0\n")
     = "parse/unknown_mnemonic/other");
  (* movsx 32-bit source = movsxd encoding (komodo relay 66621:
     Unix stat runtime block); movzx 32-bit and unsized movsx
     are rejected by as and must fall back *)
  let contains hay needle =
    let hl = String.length hay and nl = String.length needle in
    let rec go i = i + nl <= hl && (String.sub hay i nl = needle || go (i + 1)) in
    go 0
  in
  let encoded_bytes src =
    match Obj_encode.encode_string src with Ok b -> b | Error _ -> ""
  in
  check "movsx r64, dword ptr encodes as movsxd"
    (contains
       (encoded_bytes (hdr ^ "    movsx rax, dword ptr [rax+24]\n    ret\n"))
       "\x48\x63\x40\x18");
  check "movsx r32, dword ptr encodes as movsxd"
    (contains
       (encoded_bytes (hdr ^ "    movsx eax, dword ptr [rax+24]\n    ret\n"))
       "\x63\x40\x18");
  check "movsx r8, dword ptr [r9+24] rex bits"
    (contains
       (encoded_bytes (hdr ^ "    movsx r8, dword ptr [r9+24]\n    ret\n"))
       "\x4d\x63\x41\x18");
  check "movsx r64, r32 encodes as movsxd"
    (contains
       (encoded_bytes (hdr ^ "    movsx rax, eax\n    ret\n"))
       "\x48\x63\xc0");
  (* r15 fifth-pin forms (muse 77632): call/push through r15 and
     flush/reload/arg movs must direct-encode with REX.B *)
  check "call r15 encodes"
    (contains (encoded_bytes (hdr ^ "    call r15\n    ret\n"))
       "\x41\xff\xd7");
  check "push r15 encodes"
    (contains (encoded_bytes (hdr ^ "    push r15\n    pop r15\n    ret\n"))
       "\x41\x57\x41\x5f");
  check "mov slot, r15 flush encodes"
    (contains
       (encoded_bytes (hdr ^ "    mov qword ptr [rbp-8], r15\n    ret\n"))
       "\x4c\x89\x7d\xf8");
  check "mov r15, slot reload encodes"
    (contains
       (encoded_bytes (hdr ^ "    mov r15, qword ptr [rbp-8]\n    ret\n"))
       "\x4c\x8b\x7d\xf8");
  check "mov rdi, r15 arg encodes"
    (contains (encoded_bytes (hdr ^ "    mov rdi, r15\n    ret\n"))
       "\x4c\x89\xff");
  check "movzx 32-bit source falls back"
    (not (encodes (hdr ^ "    movzx rax, dword ptr [rax+24]\n    ret\n")));
  check "movsx unsized mem falls back"
    (not (encodes (hdr ^ "    movsx rax, [rax+24]\n    ret\n")));
  check "scale overflow falls back not crash"
    (not (encodes (hdr ^ "    mov rax, [rbx + rcx*99999999999999999999] # x\n    ret\n")));
  (* cc_code_at zero-alloc guard: every cc alias encodes in all
     three families, invalid cc still falls back *)
  let ccs =
    [ "o"; "no"; "b"; "c"; "nae"; "ae"; "nb"; "nc"; "e"; "z"; "ne";
      "nz"; "be"; "na"; "a"; "nbe"; "s"; "ns"; "p"; "pe"; "np"; "po";
      "l"; "nge"; "ge"; "nl"; "le"; "ng"; "g"; "nle" ]
  in
  check "all cc aliases j/set/cmov encode"
    (List.for_all
       (fun cc ->
         encodes (hdr ^ "    j" ^ cc ^ " f\n    ret\n")
         && encodes (hdr ^ "    set" ^ cc ^ " al\n    ret\n")
         && encodes (hdr ^ "    cmov" ^ cc ^ " rax, rcx\n    ret\n"))
       ccs);
  check "invalid cc falls back"
    (not (encodes (hdr ^ "    jxx f\n    ret\n"))
     && not (encodes (hdr ^ "    setxx al\n    ret\n"))
     && not (encodes (hdr ^ "    cmovxx rax, rcx\n    ret\n")));
  (* GG audit A1: movups/movupd are the unaligned 0f10/0f11
     forms, not the aligned movaps/movapd 0f28/0f29 (emit_asm
     generates movups on unaligned addresses) *)
  check "movups load is 0f10 not 0f28"
    (contains (encoded_bytes (hdr ^ "    movups xmm0, [rax]\n    ret\n"))
       "\x0f\x10\x00"
     && not (contains (encoded_bytes (hdr ^ "    movups xmm0, [rax]\n    ret\n"))
               "\x0f\x28\x00"));
  check "movups store is 0f11"
    (contains (encoded_bytes (hdr ^ "    movups [rax], xmm0\n    ret\n"))
       "\x0f\x11\x00");
  check "movupd load is 660f10 not 660f28"
    (contains (encoded_bytes (hdr ^ "    movupd xmm0, [rax]\n    ret\n"))
       "\x66\x0f\x10\x00"
     && not (contains (encoded_bytes (hdr ^ "    movupd xmm0, [rax]\n    ret\n"))
               "\x66\x0f\x28\x00"));
  check "movupd store is 660f11"
    (contains (encoded_bytes (hdr ^ "    movupd [rax], xmm0\n    ret\n"))
       "\x66\x0f\x11\x00");
  check "movaps/movapd stay 0f28/660f28"
    (contains (encoded_bytes (hdr ^ "    movaps xmm0, [rax]\n    ret\n"))
       "\x0f\x28\x00"
     && contains (encoded_bytes (hdr ^ "    movapd xmm0, [rax]\n    ret\n"))
          "\x66\x0f\x28\x00");
  (* GG audit A2: width-64 imm32 sign-extended forms (alu/test/
     imul) must reject immediates outside i32, not truncate *)
  check "add rax, 2147483648 falls back"
    (not (encodes (hdr ^ "    add rax, 2147483648\n    ret\n")));
  check "add rax, i32 bounds encode"
    (encodes (hdr ^ "    add rax, -2147483648\n    ret\n")
     && encodes (hdr ^ "    add rax, 2147483647\n    ret\n"));
  check "cmp qword ptr [rax], 5000000000 falls back"
    (not (encodes (hdr ^ "    cmp qword ptr [rax], 5000000000\n    ret\n")));
  check "test rax, 4294967296 falls back"
    (not (encodes (hdr ^ "    test rax, 4294967296\n    ret\n")));
  check "imul rax, rbx, 2147483648 falls back"
    (not (encodes (hdr ^ "    imul rax, rbx, 2147483648\n    ret\n")));
  check "add eax, 2147483648 still encodes (u32)"
    (encodes (hdr ^ "    add eax, 2147483648\n    ret\n"));
  (* GG audit A5: lock requires a memory destination *)
  check "lock add rax, rcx falls back"
    (not (encodes (hdr ^ "    lock add rax, rcx\n    ret\n")));
  check "lock inc rax falls back"
    (not (encodes (hdr ^ "    lock inc rax\n    ret\n")));
  check "lock xchg rax, rcx falls back"
    (not (encodes (hdr ^ "    lock xchg rax, rcx\n    ret\n")));
  check "lock add [rax], rcx encodes"
    (encodes (hdr ^ "    lock add [rax], rcx\n    ret\n"));
  check "lock inc qword ptr [rax] encodes"
    (encodes (hdr ^ "    lock inc qword ptr [rax]\n    ret\n"));
  (* .weak (AZ whole-link): object-mode function symbols and
     their bare aliases encode with STB_WEAK binding so closure
     copies across crate objects link without multiple-
     definition errors; a call to a weak-defined label must
     relocate against the symbol, not the section, or the
     linker could not interpose the winning copy *)
  let weak_src =
    ".intel_syntax noprefix\n.text\n"
    ^ "    .weak sa_f_f\n    .type sa_f_f, @function\n"
    ^ "sa_f_f:\n    call sa_f_f\n    ret\n"
    ^ "    .weak f\n    .type f, @function\n    .set f, sa_f_f\n"
    ^ "    .section .note.GNU-stack,\"\",@progbits\n"
  in
  check "weak symbols direct-encode"
    (encodes weak_src);
  check "weak binding byte in symtab (STB_WEAK|STT_FUNC = 0x22)"
    (contains (encoded_bytes weak_src) "\x22");
  (* AR encode: hot mnem/reg dispatch, int imm/disp fast path
     with generic bail for out-of-cap values, section direct
     writes (.fill/.zero/padding), .L label handling *)
  check "hot dispatch mov/lea/call/alu/shift encode"
    (contains
       (encoded_bytes
          (hdr
           ^ "    mov rax, [rbp-8]\n    mov [rax+16], rcx\n"
           ^ "    lea rdi, [rbp-32]\n    add rax, 8\n    cmp rax, rcx\n"
           ^ "    shl rax, 3\n    test rax, rax\n    imul rax, rcx\n"
           ^ "    movzx eax, byte ptr [rax]\n    push rbp\n    pop rbp\n"
           ^ "    call g\n    jmp g\ng:\n    ret\n"))
       "\x48\x8b\x45\xf8");
  check "big imm64 bails to generic exact value"
    (contains
       (encoded_bytes
          (hdr ^ "    movabs rax, 0x123456789abcdef0\n    ret\n"))
       "\x48\xb8\xf0\xde\xbc\x9a\x78\x56\x34\x12");
  check "min int64 imm bails to generic exact value"
    (contains
       (encoded_bytes
          (hdr ^ "    movabs rax, -9223372036854775808\n    ret\n"))
       "\x48\xb8\x00\x00\x00\x00\x00\x00\x00\x80");
  check "huge disp falls back not crash"
    (not (encodes (hdr ^ "    mov rax, [rbp-9999999999999]\n    ret\n")));
  check "duplicate local label falls back"
    (bucket (hdr ^ ".L1:\n    nop\n.L1:\n    ret\n")
     = "encode/duplicate_label");
  check "fill zero align section writes encode"
    (encodes
       (hdr
        ^ "    ret\n    .p2align 4\n    .section .rodata\n"
        ^ "msg:\n    .fill 40, 2, 0x1234\n    .zero 33\n"
        ^ "    .section .note.GNU-stack,\"\",@progbits\n"));
  check "qword ptr imm and index mem encode"
    (encodes
       (hdr
        ^ "    mov qword ptr [rax+8], 0\n"
        ^ "    mov rcx, [rbx + rcx*4 - 32]\n    ret\n"));
  (* rel8 relaxation: same-section jmp .L / jcc shrink, named
     jmp and call keep rel32/PLT32, far branches stay rel32 *)
  check "rel8 jmp forward"
    (contains (encoded_bytes (hdr ^ "    jmp .Lx\n    ret\n.Lx:\n    ret\n"))
       "\xeb\x01\xc3\xc3");
  check "rel8 jne backward"
    (contains
       (encoded_bytes (hdr ^ ".Lx:\n    add rax, 1\n    jne .Lx\n    ret\n"))
       "\x48\x83\xc0\x01\x75\xfa\xc3");
  check "rel8 je to named same-section label"
    (contains (encoded_bytes (hdr ^ "    je g\n    ret\ng:\n    ret\n"))
       "\x74\x01\xc3\xc3");
  check "named jmp stays rel32 PLT"
    (contains (encoded_bytes (hdr ^ "    jmp ext\n    ret\n"))
       "\xe9\x00\x00\x00\x00");
  check "call .L stays rel32"
    (contains (encoded_bytes (hdr ^ "    call .Lx\n    ret\n.Lx:\n    ret\n"))
       "\xe8\x01\x00\x00\x00\xc3\xc3");
  let nops n = String.concat "" (List.init n (fun _ -> "    nop\n")) in
  check "far je stays rel32"
    (contains
       (encoded_bytes (hdr ^ "    je .Lx\n" ^ nops 200 ^ ".Lx:\n    ret\n"))
       "\x0f\x84\xc8\x00\x00\x00");
  check "rel8 boundary forward 127 shrinks, 128 stays"
    (contains
       (encoded_bytes (hdr ^ "    je .Lx\n" ^ nops 127 ^ ".Lx:\n    ret\n"))
       "\x74\x7f"
     && contains
          (encoded_bytes (hdr ^ "    je .Lx\n" ^ nops 128 ^ ".Lx:\n    ret\n"))
          "\x0f\x84\x80\x00\x00\x00");
  (* second-order: outer je is 131 bytes out at rel32 sizes, but
     40 inner short jmps shrink the gap into rel8 range *)
  let inner =
    String.concat ""
      (List.init 40 (fun i ->
         Printf.sprintf "    jmp .Li%d\n.Li%d:\n" i i))
  in
  check "rel8 second-order shrink"
    (contains
       (encoded_bytes
          (hdr ^ "    je .Lx\n" ^ inner ^ nops 11 ^ ".Lx:\n    ret\n"))
       "\x74");
  (* SA_NO_REL8=1 restores rel32 encoding *)
  Unix.putenv "SA_NO_REL8" "1";
  check "SA_NO_REL8 disables relaxation"
    (contains (encoded_bytes (hdr ^ "    jmp .Lx\n    ret\n.Lx:\n    ret\n"))
       "\xe9\x01\x00\x00\x00\xc3\xc3");
  Unix.putenv "SA_NO_REL8" "";
  (* whole-program --emit-obj shapes (2026-12-28): .equ heap
     bound with +/-/*/ expressions, .ascii \n and short octal,
     multi-value .byte/.quad, .skip incl. 256MiB .bss arena
     (NOBITS length only), xchg al, ah high-byte pair *)
  check "whole equ/ascii/byte/quad/skip/xchg shapes encode"
    (encodes
       (".intel_syntax noprefix\n    .equ SA_HEAP_BYTES, 268435456\n"
        ^ ".text\n.globl _start\n_start:\n"
        ^ "    cmp rax, SA_HEAP_BYTES\n"
        ^ "    cmp rax, SA_HEAP_BYTES-16896\n"
        ^ "    xchg al, ah\n    ret\n"
        ^ "    .section .rodata\nmsg:\n"
        ^ "    .ascii \"SA_HEAP_BYTES\\n\\0\"\n"
        ^ "tbl:\n    .byte 255,0,1,2\n    .quad 32,48,64\n"
        ^ "    .section .data\nsa_argc: .quad 0\n"
        ^ "    .section .bss\nsa_heap: .skip SA_HEAP_BYTES\n"
        ^ "sa_heap_meta: .skip SA_HEAP_BYTES/16\n"
        ^ "    .section .note.GNU-stack,\"\",@progbits\n"));
  check "equ token inside ascii not substituted"
    (ascii_bytes
       "    .equ SA_HEAP_BYTES, 268435456\n    .ascii \"SA_HEAP_BYTES\"\n"
     = Ok "SA_HEAP_BYTES");
  check "ascii newline and short octal escapes"
    (ascii_bytes "    .ascii \"a\\nb\\0c\"\n" = Ok "a\nb\x00c");
  check "high-byte with REX sibling falls back"
    (not (encodes (hdr ^ "    xchg ah, r8b\n    ret\n"))
     && not (encodes (hdr ^ "    mov ah, spl\n    ret\n")));
  check "bad equ form falls back"
    (not (encodes (hdr ^ "    .equ X, label\n    ret\n")));
  if !failures > 0 then begin
    Printf.printf "%d failures\n%!" !failures;
    exit 1
  end else
    Printf.printf "all obj_encode tests passed\n%!"
