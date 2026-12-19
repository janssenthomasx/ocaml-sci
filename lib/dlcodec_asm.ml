(* sa_dlcodec_* ASM surfaces: callback-free streaming brotli / zstd
   decoder handles for sqrequest's sq_decode_dl (relay 68783).
   Dynamic mode dlopens libbrotlidec.so.1 / libzstd.so.1 lazily via
   the PLT (SA_DLCODEC_BROTLI_LIB / SA_DLCODEC_ZSTD_LIB override,
   test-fixture precedent as SA_KEYRING_LIB); static mode cannot
   dlopen, so open reports LIB_MISSING (3) for a valid kind and the
   frontend falls back to its system decoder subprocess.  Status
   codes match lib/dlcodec_stubs.c exactly:
     0 OK/NEED_INPUT 1 MORE_OUTPUT 2 FRAME_END 3 LIB_MISSING
     4 DECODE_ERROR 5 TRUNCATED 6 INVALID 7 SYMBOL_MISSING
     8 CREATE_FAILED 9 NOMEM 10 BUFFER_TOO_SMALL
   Handles are malloc'd structs on a live list guarded by a spinlock
   (loader cache + list only; decode itself holds no lock, so
   concurrent decoder threads run in parallel).  One handle is
   driven by one owner at a time; close unlinks before freeing, so
   a double close reports INVALID instead of crashing.
   State (sa_dlcodec_state, .bss, 128B): +0 lock +8 live head,
   brotli loader at +16, zstd loader at +56; loader fields
   +0 path copy +8 status +16 create +24 destroy +32 decompress
   (+40 is_error +48 error_name, zstd only).
   Handle struct (320B): +0 magic +8 kind +16 decoder +24 boundary
   +32 any_frame +40 next_live +48 error text[256]. *)

let names =
  "sa_dlcodec_open sa_dlcodec_feed sa_dlcodec_finish \
   sa_dlcodec_error sa_dlcodec_close"

let emit_static e =
  e {|# ---- dlcodec static: no dlopen, LIB_MISSING fallback signal ----
sa_dlcodec_open:
    test rdx, rdx
    jz .Ldlcs_invalid
    mov qword ptr [rdx], 0
    test rdi, rdi
    jz .Ldlcs_invalid
    cmp rsi, 2
    je .Ldlcs_br
    cmp rsi, 4
    jne .Ldlcs_invalid
    cmp dword ptr [rdi], 0x6474737a
    jne .Ldlcs_invalid
    mov eax, 3
    ret
.Ldlcs_br:
    cmp word ptr [rdi], 0x7262
    jne .Ldlcs_invalid
    mov eax, 3
    ret
.Ldlcs_invalid:
    mov eax, 6
    ret
sa_dlcodec_feed:
    test r9, r9
    jz .Ldlcs_feed_len
    mov qword ptr [r9], 0
.Ldlcs_feed_len:
    mov rax, [rsp+8]
    test rax, rax
    jz .Ldlcs_feed_out
    mov qword ptr [rax], 0
.Ldlcs_feed_out:
    mov eax, 6
    ret
sa_dlcodec_finish:
    mov eax, 6
    ret
sa_dlcodec_error:
    test rcx, rcx
    jz .Ldlcs_err_out
    mov qword ptr [rcx], 0
.Ldlcs_err_out:
    mov eax, 6
    ret
sa_dlcodec_close:
    mov eax, 6
    ret|}

let emit_dynamic e =
  e {|# ---- dlcodec dynamic: dlopen brotli/zstd streaming handles ----
.Ldlc_acquire:
    push r8
    push r9
    sub rsp, 8
.Ldlc_acquire_loop:
    lea rax, [rip + sa_dlcodec_state]
    mov ecx, 1
    lock xchg [rax], ecx
    test ecx, ecx
    jz .Ldlc_acquire_done
    pause
    call sched_yield@PLT
    jmp .Ldlc_acquire_loop
.Ldlc_acquire_done:
    add rsp, 8
    pop r9
    pop r8
    ret
.Ldlc_release:
    lea rax, [rip + sa_dlcodec_state]
    mov dword ptr [rax], 0
    ret
.Ldlc_streq:
    xor ecx, ecx
.Ldlc_streq_loop:
    mov al, [rdi+rcx]
    cmp al, [rsi+rcx]
    jne .Ldlc_streq_no
    test al, al
    jz .Ldlc_streq_yes
    inc rcx
    jmp .Ldlc_streq_loop
.Ldlc_streq_yes:
    mov eax, 1
    ret
.Ldlc_streq_no:
    xor eax, eax
    ret
# .Ldlc_kind: rdi=ptr rsi=len -> eax 1 br / 2 zstd / 0
.Ldlc_kind:
    cmp rsi, 2
    je .Ldlc_kind_br
    cmp rsi, 4
    jne .Ldlc_kind_no
    cmp dword ptr [rdi], 0x6474737a
    jne .Ldlc_kind_no
    mov eax, 2
    ret
.Ldlc_kind_br:
    cmp word ptr [rdi], 0x7262
    jne .Ldlc_kind_no
    mov eax, 1
    ret
.Ldlc_kind_no:
    xor eax, eax
    ret
# .Ldlc_loader: edi=kind -> rax loader slot
.Ldlc_loader:
    lea rax, [rip + sa_dlcodec_state]
    cmp edi, 1
    je .Ldlc_loader_br
    lea rax, [rax+56]
    ret
.Ldlc_loader_br:
    lea rax, [rax+16]
    ret
# .Ldlc_validate: rdi=handle -> eax 1 live / 0; takes the lock
.Ldlc_validate:
    sub rsp, 8
    mov r8, rdi
    call .Ldlc_acquire
    lea rax, [rip + sa_dlcodec_state]
    mov rax, [rax+8]
.Ldlc_validate_loop:
    test rax, rax
    jz .Ldlc_validate_no
    cmp rax, r8
    je .Ldlc_validate_yes
    mov rax, [rax+40]
    jmp .Ldlc_validate_loop
.Ldlc_validate_yes:
    mov r9d, 1
    jmp .Ldlc_validate_out
.Ldlc_validate_no:
    xor r9d, r9d
.Ldlc_validate_out:
    call .Ldlc_release
    mov eax, r9d
    add rsp, 8
    ret
# .Ldlc_unlink: rdi=handle -> eax 1 unlinked / 0; takes the lock
.Ldlc_unlink:
    sub rsp, 8
    mov r8, rdi
    call .Ldlc_acquire
    lea rax, [rip + sa_dlcodec_state]
    lea rcx, [rax+8]
    mov rax, [rcx]
.Ldlc_unlink_loop:
    test rax, rax
    jz .Ldlc_unlink_no
    cmp rax, r8
    je .Ldlc_unlink_yes
    lea rcx, [rax+40]
    mov rax, [rcx]
    jmp .Ldlc_unlink_loop
.Ldlc_unlink_yes:
    mov rdx, [rax+40]
    mov [rcx], rdx
    mov r9d, 1
    jmp .Ldlc_unlink_out
.Ldlc_unlink_no:
    xor r9d, r9d
.Ldlc_unlink_out:
    call .Ldlc_release
    mov eax, r9d
    add rsp, 8
    ret
# .Ldlc_ensure: edi=kind -> eax status; caller holds the lock.
#   frame: push rbx,r12,r13,r14 + sub 24 -> rsp%16=0 at calls;
#   [rsp]=lib handle [rsp+8]=path [rsp+16]=kind
.Ldlc_ensure:
    push rbx
    push r12
    push r13
    push r14
    sub rsp, 24
    mov [rsp+16], rdi
    call .Ldlc_loader
    mov r12, rax
    cmp qword ptr [rsp+16], 1
    je .Ldlc_ensure_br_env
    lea rdi, [rip + .Ldlc_zstd_env]
    jmp .Ldlc_ensure_getenv
.Ldlc_ensure_br_env:
    lea rdi, [rip + .Ldlc_br_env]
.Ldlc_ensure_getenv:
    call getenv@PLT
    test rax, rax
    jz .Ldlc_ensure_default
    cmp byte ptr [rax], 0
    jne .Ldlc_ensure_have
.Ldlc_ensure_default:
    cmp qword ptr [rsp+16], 1
    je .Ldlc_ensure_br_def
    lea rax, [rip + .Ldlc_zstd_lib]
    jmp .Ldlc_ensure_have
.Ldlc_ensure_br_def:
    lea rax, [rip + .Ldlc_br_lib]
.Ldlc_ensure_have:
    mov rbx, rax
    mov rdi, [r12]
    test rdi, rdi
    jz .Ldlc_ensure_load
    mov rsi, rbx
    call .Ldlc_streq
    test eax, eax
    jz .Ldlc_ensure_load
    mov rax, [r12+8]
    jmp .Ldlc_ensure_out
.Ldlc_ensure_load:
    xor ecx, ecx
.Ldlc_ensure_len:
    cmp byte ptr [rbx+rcx], 0
    je .Ldlc_ensure_dup
    inc rcx
    jmp .Ldlc_ensure_len
.Ldlc_ensure_dup:
    lea rdi, [rcx+1]
    mov r13, rcx
    call malloc@PLT
    test rax, rax
    jz .Ldlc_ensure_nomem
    mov r14, rax
    mov rdi, rax
    mov rsi, rbx
    lea rcx, [r13+1]
    cld
    rep movsb
    mov rdi, [r12]
    test rdi, rdi
    jz .Ldlc_ensure_path_set
    call free@PLT
.Ldlc_ensure_path_set:
    mov [r12], r14
    xor eax, eax
    mov [r12+16], rax
    mov [r12+24], rax
    mov [r12+32], rax
    cmp qword ptr [rsp+16], 1
    je .Ldlc_ensure_dlopen
    mov [r12+40], rax
    mov [r12+48], rax
.Ldlc_ensure_dlopen:
    mov rdi, r14
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jz .Ldlc_ensure_missing
    mov [rsp], rax
    cmp qword ptr [rsp+16], 1
    je .Ldlc_ensure_br_syms
    mov rdi, rax
    lea rsi, [rip + .Ldlc_sym_zcreate]
    call dlsym@PLT
    mov [r12+16], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_zfree]
    call dlsym@PLT
    mov [r12+24], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_zdecomp]
    call dlsym@PLT
    mov [r12+32], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_ziserr]
    call dlsym@PLT
    mov [r12+40], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_zerrname]
    call dlsym@PLT
    mov [r12+48], rax
    cmp qword ptr [r12+16], 0
    je .Ldlc_ensure_badsym
    cmp qword ptr [r12+24], 0
    je .Ldlc_ensure_badsym
    cmp qword ptr [r12+32], 0
    je .Ldlc_ensure_badsym
    cmp qword ptr [r12+40], 0
    je .Ldlc_ensure_badsym
    jmp .Ldlc_ensure_ready
.Ldlc_ensure_br_syms:
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_brcreate]
    call dlsym@PLT
    mov [r12+16], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_brdestroy]
    call dlsym@PLT
    mov [r12+24], rax
    mov rdi, [rsp]
    lea rsi, [rip + .Ldlc_sym_brdecomp]
    call dlsym@PLT
    mov [r12+32], rax
    cmp qword ptr [r12+16], 0
    je .Ldlc_ensure_badsym
    cmp qword ptr [r12+24], 0
    je .Ldlc_ensure_badsym
    cmp qword ptr [r12+32], 0
    je .Ldlc_ensure_badsym
.Ldlc_ensure_ready:
    mov qword ptr [r12+8], 0
    xor eax, eax
    jmp .Ldlc_ensure_out
.Ldlc_ensure_missing:
    mov qword ptr [r12+8], 3
    mov eax, 3
    jmp .Ldlc_ensure_out
.Ldlc_ensure_badsym:
    mov qword ptr [r12+8], 7
    mov eax, 7
    jmp .Ldlc_ensure_out
.Ldlc_ensure_nomem:
    mov eax, 9
.Ldlc_ensure_out:
    add rsp, 24
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
# sa_dlcodec_open(kind, kind_len, out_handle) -> status
sa_dlcodec_open:
    push rbx
    push r12
    push r13
    push r14
    sub rsp, 24
    mov rbx, rdx
    test rbx, rbx
    jz .Ldlc_open_invalid
    mov qword ptr [rbx], 0
    test rdi, rdi
    jz .Ldlc_open_invalid
    call .Ldlc_kind
    test eax, eax
    jz .Ldlc_open_invalid
    mov r12d, eax
    call .Ldlc_acquire
    mov edi, r12d
    call .Ldlc_ensure
    mov r13d, eax
    call .Ldlc_release
    test r13d, r13d
    jnz .Ldlc_open_status
    mov edi, r12d
    call .Ldlc_loader
    mov r14, rax
    cmp r12d, 1
    je .Ldlc_open_br_create
    call qword ptr [r14+16]
    jmp .Ldlc_open_created
.Ldlc_open_br_create:
    xor edi, edi
    xor esi, esi
    xor edx, edx
    call qword ptr [r14+16]
.Ldlc_open_created:
    test rax, rax
    jz .Ldlc_open_create_failed
    mov [rsp], rax
    mov edi, 320
    call malloc@PLT
    test rax, rax
    jz .Ldlc_open_nomem
    mov r13, rax
    mov rdi, rax
    xor eax, eax
    mov ecx, 320
    cld
    rep stosb
    mov rax, 0x646c636f64656331
    mov [r13], rax
    mov eax, r12d
    mov [r13+8], rax
    mov rax, [rsp]
    mov [r13+16], rax
    call .Ldlc_acquire
    lea rax, [rip + sa_dlcodec_state]
    mov rcx, [rax+8]
    mov [r13+40], rcx
    mov [rax+8], r13
    call .Ldlc_release
    mov [rbx], r13
    xor eax, eax
    jmp .Ldlc_open_out
.Ldlc_open_nomem:
    mov rdi, [rsp]
    call qword ptr [r14+24]
    mov eax, 9
    jmp .Ldlc_open_out
.Ldlc_open_create_failed:
    mov eax, 8
    jmp .Ldlc_open_out
.Ldlc_open_status:
    mov eax, r13d
    jmp .Ldlc_open_out
.Ldlc_open_invalid:
    mov eax, 6
.Ldlc_open_out:
    add rsp, 24
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
# sa_dlcodec_feed(handle, in, in_len, out, out_cap, in_used, out_len)
#   frame: rbp + rbx,r12-r15 + sub 88 -> rsp%16=0 at calls;
#   [rsp..] zout/br avail, [rsp+24..] zin/br next, [rsp+48] loader,
#   [rsp+56] in_used ptr, [rsp+64] out_len ptr, [rsp+72] result
sa_dlcodec_feed:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 88
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov [rsp+56], r9
    mov rax, [rbp+16]
    mov [rsp+64], rax
    test r9, r9
    jz .Ldlc_feed_invalid
    test rax, rax
    jz .Ldlc_feed_invalid
    mov qword ptr [r9], 0
    mov qword ptr [rax], 0
    test r15, r15
    jz .Ldlc_feed_invalid
    cmp r15, 16777216
    ja .Ldlc_feed_invalid
    cmp r13, 67108864
    ja .Ldlc_feed_invalid
    test r14, r14
    jz .Ldlc_feed_invalid
    test r13, r13
    jz .Ldlc_feed_validate
    test r12, r12
    jz .Ldlc_feed_invalid
.Ldlc_feed_validate:
    mov rdi, rbx
    call .Ldlc_validate
    test eax, eax
    jz .Ldlc_feed_invalid
    cmp qword ptr [rbx+16], 0
    je .Ldlc_feed_invalid
    cmp qword ptr [rbx+24], 0
    je .Ldlc_feed_loader
    test r13, r13
    jnz .Ldlc_feed_next_frame
    mov eax, 2
    jmp .Ldlc_feed_out
.Ldlc_feed_next_frame:
    mov qword ptr [rbx+24], 0
    cmp qword ptr [rbx+8], 1
    jne .Ldlc_feed_loader
    mov edi, 1
    call .Ldlc_loader
    mov [rsp+48], rax
    mov rdi, [rbx+16]
    call qword ptr [rax+24]
    mov qword ptr [rbx+16], 0
    mov rax, [rsp+48]
    xor edi, edi
    xor esi, esi
    xor edx, edx
    call qword ptr [rax+16]
    test rax, rax
    jz .Ldlc_feed_create_failed
    mov [rbx+16], rax
.Ldlc_feed_loader:
    mov rdi, [rbx+8]
    call .Ldlc_loader
    mov [rsp+48], rax
    cmp qword ptr [rbx+8], 1
    je .Ldlc_feed_br
    mov [rsp], r14
    mov [rsp+8], r15
    mov qword ptr [rsp+16], 0
    mov [rsp+24], r12
    mov [rsp+32], r13
    mov qword ptr [rsp+40], 0
    mov rdi, [rbx+16]
    lea rsi, [rsp]
    lea rdx, [rsp+24]
    call qword ptr [rax+32]
    mov [rsp+72], rax
    mov rax, [rsp+40]
    mov rcx, [rsp+56]
    mov [rcx], rax
    mov rax, [rsp+16]
    mov rcx, [rsp+64]
    mov [rcx], rax
    mov rdi, [rsp+72]
    mov rax, [rsp+48]
    call qword ptr [rax+40]
    test eax, eax
    jnz .Ldlc_feed_zerr
    cmp qword ptr [rsp+72], 0
    je .Ldlc_feed_frame_end
    mov rax, [rsp+16]
    cmp rax, r15
    je .Ldlc_feed_more
    mov rax, [rsp+40]
    cmp rax, r13
    jb .Ldlc_feed_more
    xor eax, eax
    jmp .Ldlc_feed_out
.Ldlc_feed_zerr:
    mov rax, [rsp+48]
    cmp qword ptr [rax+48], 0
    je .Ldlc_feed_zerr_unknown
    mov rdi, [rsp+72]
    call qword ptr [rax+48]
    test rax, rax
    jnz .Ldlc_feed_zerr_copy
.Ldlc_feed_zerr_unknown:
    lea rax, [rip + .Ldlc_unknown]
.Ldlc_feed_zerr_copy:
    lea rdi, [rbx+48]
    xor ecx, ecx
.Ldlc_feed_zerr_loop:
    cmp ecx, 255
    jae .Ldlc_feed_zerr_done
    mov dl, [rax+rcx]
    test dl, dl
    jz .Ldlc_feed_zerr_done
    mov [rdi+rcx], dl
    inc rcx
    jmp .Ldlc_feed_zerr_loop
.Ldlc_feed_zerr_done:
    mov byte ptr [rdi+rcx], 0
    mov eax, 4
    jmp .Ldlc_feed_out
.Ldlc_feed_br:
    mov [rsp], r13
    mov [rsp+8], r12
    mov [rsp+16], r15
    mov [rsp+24], r14
    mov rdi, [rbx+16]
    lea rsi, [rsp]
    lea rdx, [rsp+8]
    lea rcx, [rsp+16]
    lea r8, [rsp+24]
    xor r9d, r9d
    mov rax, [rsp+48]
    call qword ptr [rax+32]
    mov [rsp+72], rax
    mov rax, r13
    sub rax, [rsp]
    mov rcx, [rsp+56]
    mov [rcx], rax
    mov rax, r15
    sub rax, [rsp+16]
    mov rcx, [rsp+64]
    mov [rcx], rax
    cmp qword ptr [rsp+72], 1
    je .Ldlc_feed_frame_end
    cmp qword ptr [rsp+72], 3
    je .Ldlc_feed_more
    cmp qword ptr [rsp+72], 2
    jne .Ldlc_feed_brerr
    mov rax, [rsp+56]
    mov rax, [rax]
    cmp rax, r13
    jb .Ldlc_feed_more
    xor eax, eax
    jmp .Ldlc_feed_out
.Ldlc_feed_brerr:
    lea rsi, [rip + .Ldlc_br_err]
    lea rdi, [rbx+48]
    mov ecx, 20
    cld
    rep movsb
    mov eax, 4
    jmp .Ldlc_feed_out
.Ldlc_feed_frame_end:
    mov qword ptr [rbx+24], 1
    mov qword ptr [rbx+32], 1
    mov eax, 2
    jmp .Ldlc_feed_out
.Ldlc_feed_more:
    mov eax, 1
    jmp .Ldlc_feed_out
.Ldlc_feed_create_failed:
    mov eax, 8
    jmp .Ldlc_feed_out
.Ldlc_feed_invalid:
    mov eax, 6
.Ldlc_feed_out:
    add rsp, 88
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret
sa_dlcodec_finish:
    sub rsp, 8
    mov r8, rdi
    call .Ldlc_validate
    test eax, eax
    jz .Ldlc_finish_invalid
    cmp qword ptr [r8+16], 0
    je .Ldlc_finish_trunc
    cmp qword ptr [r8+32], 0
    je .Ldlc_finish_trunc
    cmp qword ptr [r8+24], 0
    je .Ldlc_finish_trunc
    mov eax, 2
    jmp .Ldlc_finish_out
.Ldlc_finish_trunc:
    mov eax, 5
    jmp .Ldlc_finish_out
.Ldlc_finish_invalid:
    mov eax, 6
.Ldlc_finish_out:
    add rsp, 8
    ret
# sa_dlcodec_error(handle, out, cap, out_len) -> 0 / 6 / 10
sa_dlcodec_error:
    push rbx
    push r12
    push r13
    sub rsp, 16
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    test rcx, rcx
    jz .Ldlc_error_invalid
    mov [rsp], rcx
    mov qword ptr [rcx], 0
    test r13, r13
    jz .Ldlc_error_validate
    test r12, r12
    jz .Ldlc_error_invalid
.Ldlc_error_validate:
    mov rdi, rbx
    call .Ldlc_validate
    test eax, eax
    jz .Ldlc_error_invalid
    lea rsi, [rbx+48]
    xor ecx, ecx
.Ldlc_error_len:
    cmp byte ptr [rsi+rcx], 0
    je .Ldlc_error_have_len
    inc rcx
    jmp .Ldlc_error_len
.Ldlc_error_have_len:
    mov rax, [rsp]
    mov [rax], rcx
    cmp r13, rcx
    jae .Ldlc_error_copy
    mov rcx, r13
    mov rdi, r12
    cld
    rep movsb
    mov eax, 10
    jmp .Ldlc_error_out
.Ldlc_error_copy:
    mov rdi, r12
    cld
    rep movsb
    xor eax, eax
    jmp .Ldlc_error_out
.Ldlc_error_invalid:
    mov eax, 6
.Ldlc_error_out:
    add rsp, 16
    pop r13
    pop r12
    pop rbx
    ret
sa_dlcodec_close:
    push rbx
    push r12
    sub rsp, 8
    mov rbx, rdi
    call .Ldlc_unlink
    test eax, eax
    jz .Ldlc_close_invalid
    mov rdi, [rbx+8]
    call .Ldlc_loader
    mov r12, rax
    cmp qword ptr [rbx+16], 0
    je .Ldlc_close_free
    mov rdi, [rbx+16]
    call qword ptr [r12+24]
.Ldlc_close_free:
    mov qword ptr [rbx], 0
    mov rdi, rbx
    call free@PLT
    xor eax, eax
    jmp .Ldlc_close_out
.Ldlc_close_invalid:
    mov eax, 6
.Ldlc_close_out:
    add rsp, 8
    pop r12
    pop rbx
    ret
.Ldlc_br_env: .asciz "SA_DLCODEC_BROTLI_LIB"
.Ldlc_zstd_env: .asciz "SA_DLCODEC_ZSTD_LIB"
.Ldlc_br_lib: .asciz "libbrotlidec.so.1"
.Ldlc_zstd_lib: .asciz "libzstd.so.1"
.Ldlc_sym_brcreate: .asciz "BrotliDecoderCreateInstance"
.Ldlc_sym_brdestroy: .asciz "BrotliDecoderDestroyInstance"
.Ldlc_sym_brdecomp: .asciz "BrotliDecoderDecompressStream"
.Ldlc_sym_zcreate: .asciz "ZSTD_createDCtx"
.Ldlc_sym_zfree: .asciz "ZSTD_freeDCtx"
.Ldlc_sym_zdecomp: .asciz "ZSTD_decompressStream"
.Ldlc_sym_ziserr: .asciz "ZSTD_isError"
.Ldlc_sym_zerrname: .asciz "ZSTD_getErrorName"
.Ldlc_br_err: .asciz "brotli decode error"
.Ldlc_unknown: .asciz "unknown"|}
