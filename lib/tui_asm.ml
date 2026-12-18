(* ASM emission for the sa_std_tui family.  Mirrors lib/tui.ml
   semantics byte for byte; see docs/TUI.md for the ABI.
   Link-on-demand: helpers and each extern body are emitted only
   when the program declares them (supported alone pulls nothing). *)

let tui_externs =
  [ "sa_std_tui_supported"; "sa_std_tui_create"; "sa_std_tui_destroy"; "sa_std_tui_enter"; "sa_std_tui_leave"; "sa_std_tui_resize"; "sa_std_tui_size"; "sa_std_tui_clear"; "sa_std_tui_invalidate"; "sa_std_tui_set_cell"; "sa_std_tui_write_text"; "sa_std_tui_render"; "sa_std_tui_flush"; "sa_std_tui_feed"; "sa_std_tui_poll_event"; "sa_std_tui_set_cursor" ]

let helpers =
  [ {|.Ltui_lookup:
    test rdi, rdi
    jle .Ltui_lookup_bad
    mov rax, rdi
    dec rax
    and eax, 15
    shl rax, 13
    lea rcx, [rip + sa_tui_slots]
    add rax, rcx
    cmp [rax], rdi
    jne .Ltui_lookup_bad
    ret
.Ltui_lookup_bad:
    xor eax, eax
    ret
.Ltui_alloc_cells:
    mov rax, rdi
    imul rax, rsi
    shl rax, 5
    mov rsi, rax
    xor edi, edi
    mov edx, 3
    mov r10d, 34
    mov r8, -1
    xor r9d, r9d
    mov eax, 9
    syscall
    cmp rax, -4095
    jae .Ltui_alloc_fail
    ret
.Ltui_alloc_fail:
    xor eax, eax
    ret
.Ltui_init_cells:
    xor ecx, ecx
.Ltui_init_loop:
    cmp rcx, rsi
    jae .Ltui_init_done
    mov rax, rcx
    shl rax, 4
    mov rdx, 0xFFFFFFFF00000020
    mov [rdi+rax], rdx
    mov rdx, 0x00000000FFFFFFFF
    mov [rdi+rax+8], rdx
    mov r8, rsi
    shl r8, 4
    add r8, rdi
    mov rdx, 0x00000000FFFFFFFF
    mov [r8+rax], rdx
    mov qword ptr [r8+rax+8], 0
    inc rcx
    jmp .Ltui_init_loop
.Ltui_init_done:
    ret
.Ltui_fill_cur:
    mov rsi, [rdi+8]
    imul rsi, [rdi+16]
    mov rdi, [rdi+24]
    xor ecx, ecx
.Ltui_fill_cur_loop:
    cmp rcx, rsi
    jae .Ltui_fill_done
    mov rax, rcx
    shl rax, 4
    mov rdx, 0xFFFFFFFF00000020
    mov [rdi+rax], rdx
    mov rdx, 0x00000000FFFFFFFF
    mov [rdi+rax+8], rdx
    inc rcx
    jmp .Ltui_fill_cur_loop
.Ltui_fill_done:
    ret
.Ltui_fill_prev:
    mov rsi, [rdi+8]
    imul rsi, [rdi+16]
    mov rdi, [rdi+32]
    xor ecx, ecx
.Ltui_fill_prev_loop:
    cmp rcx, rsi
    jae .Ltui_fill_done
    mov rax, rcx
    shl rax, 4
    mov rdx, 0x00000000FFFFFFFF
    mov [rdi+rax], rdx
    mov qword ptr [rdi+rax+8], 0
    inc rcx
    jmp .Ltui_fill_prev_loop
.Ltui_write_all:
    mov r8, rdi
    mov r9, rsi
    mov r10, rdx
.Ltui_wa_loop:
    test r10, r10
    jle .Ltui_wa_ok
    mov rdi, r8
    mov rsi, r9
    mov rdx, r10
    mov eax, 1
    syscall
    cmp rax, -4
    je .Ltui_wa_loop
    test rax, rax
    jle .Ltui_wa_fail
    add r9, rax
    sub r10, rax
    jmp .Ltui_wa_loop
.Ltui_wa_ok:
    xor eax, eax
    ret
.Ltui_wa_fail:
    mov eax, -1
    ret
.Ltui_putc:
    test r13, r13
    jz .Ltui_putc_count
    mov [r13+r14], al
.Ltui_putc_count:
    inc r14
    ret
.Ltui_puts:
    test rdx, rdx
    jle .Ltui_puts_done
.Ltui_puts_loop:
    mov al, [rsi]
    inc rsi
    dec rdx
    test r13, r13
    jz .Ltui_puts_count
    mov [r13+r14], al
.Ltui_puts_count:
    inc r14
    test rdx, rdx
    jg .Ltui_puts_loop
.Ltui_puts_done:
    ret
.Ltui_putdec:
    sub rsp, 40
    lea rsi, [rsp+40]
    xor ecx, ecx
    test rax, rax
    jnz .Ltui_putdec_loop
    dec rsi
    mov byte ptr [rsi], 48
    inc rcx
    jmp .Ltui_putdec_out
.Ltui_putdec_loop:
    test rax, rax
    jz .Ltui_putdec_out
    xor edx, edx
    mov r8d, 10
    div r8
    add dl, 48
    dec rsi
    mov [rsi], dl
    inc rcx
    jmp .Ltui_putdec_loop
.Ltui_putdec_out:
    mov rdx, rcx
    call .Ltui_puts
    add rsp, 40
    ret
.Ltui_render_core:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 80
    mov r12, rdi
    mov r13, rsi
    xor r14d, r14d
    xor r15d, r15d
    mov rbx, [r12+8]
    imul rbx, [r12+16]
    mov qword ptr [rbp-56], 0
    mov qword ptr [rbp-72], -1
    mov qword ptr [rbp-80], -2
    mov qword ptr [rbp-88], 0
    mov qword ptr [rbp-96], 0
    mov qword ptr [rbp-104], 0
.Ltui_rc_loop:
    cmp r15, rbx
    jae .Ltui_rc_end
    mov rax, r15
    shl rax, 4
    mov rcx, [r12+24]
    add rcx, rax
    mov [rbp-48], rcx
    mov rdx, [r12+32]
    add rdx, rax
    mov rax, [rcx]
    cmp rax, [rdx]
    jne .Ltui_rc_emit
    mov rax, [rcx+8]
    cmp rax, [rdx+8]
    je .Ltui_rc_next
.Ltui_rc_emit:
    mov qword ptr [rbp-56], 1
    cmp [rbp-72], r15
    je .Ltui_rc_cup_done
    lea rsi, [rip + .Ltui_csi]
    mov edx, 2
    call .Ltui_puts
    mov rax, r15
    xor edx, edx
    div qword ptr [r12+8]
    mov [rbp-64], rdx
    inc rax
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rax, [rbp-64]
    inc rax
    call .Ltui_putdec
    mov al, 72
    call .Ltui_putc
.Ltui_rc_cup_done:
    mov rax, [rbp-104]
    inc rax
    cmp rax, [r12+8]
    jae .Ltui_rc_expect_none
    lea rax, [r15+1]
    mov [rbp-72], rax
    jmp .Ltui_rc_style
.Ltui_rc_expect_none:
    mov qword ptr [rbp-72], -1
.Ltui_rc_style:
    mov rcx, [rbp-48]
    mov eax, [rcx+4]
    cmp rax, [rbp-80]
    jne .Ltui_rc_sgr
    mov eax, [rcx+8]
    cmp rax, [rbp-88]
    jne .Ltui_rc_sgr
    mov eax, [rcx+12]
    cmp rax, [rbp-96]
    je .Ltui_rc_cp_emit
.Ltui_rc_sgr:
    mov eax, [rcx+4]
    mov [rbp-80], rax
    mov eax, [rcx+8]
    mov [rbp-88], rax
    mov eax, [rcx+12]
    mov [rbp-96], rax
    lea rsi, [rip + .Ltui_sgr0]
    mov edx, 3
    call .Ltui_puts
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 1
    jz .Ltui_rc_a2
    lea rsi, [rip + .Ltui_semi1]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a2:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 2
    jz .Ltui_rc_a4
    lea rsi, [rip + .Ltui_semi2]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a4:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 4
    jz .Ltui_rc_a8
    lea rsi, [rip + .Ltui_semi3]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a8:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 8
    jz .Ltui_rc_a16
    lea rsi, [rip + .Ltui_semi4]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a16:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 16
    jz .Ltui_rc_a32
    lea rsi, [rip + .Ltui_semi5]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a32:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 32
    jz .Ltui_rc_a64
    lea rsi, [rip + .Ltui_semi7]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_a64:
    mov rcx, [rbp-48]
    test dword ptr [rcx+12], 64
    jz .Ltui_rc_fg
    lea rsi, [rip + .Ltui_semi9]
    mov edx, 2
    call .Ltui_puts
.Ltui_rc_fg:
    mov rcx, [rbp-48]
    cmp dword ptr [rcx+4], -1
    je .Ltui_rc_bg
    lea rsi, [rip + .Ltui_fgpre]
    mov edx, 6
    call .Ltui_puts
    mov rcx, [rbp-48]
    mov eax, [rcx+4]
    shr eax, 16
    and eax, 255
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rcx, [rbp-48]
    mov eax, [rcx+4]
    shr eax, 8
    and eax, 255
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rcx, [rbp-48]
    mov eax, [rcx+4]
    and eax, 255
    call .Ltui_putdec
.Ltui_rc_bg:
    mov rcx, [rbp-48]
    cmp dword ptr [rcx+8], -1
    je .Ltui_rc_m
    lea rsi, [rip + .Ltui_bgpre]
    mov edx, 6
    call .Ltui_puts
    mov rcx, [rbp-48]
    mov eax, [rcx+8]
    shr eax, 16
    and eax, 255
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rcx, [rbp-48]
    mov eax, [rcx+8]
    shr eax, 8
    and eax, 255
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rcx, [rbp-48]
    mov eax, [rcx+8]
    and eax, 255
    call .Ltui_putdec
.Ltui_rc_m:
    mov al, 109
    call .Ltui_putc
.Ltui_rc_cp_emit:
    mov rcx, [rbp-48]
    mov eax, [rcx]
    test eax, eax
    jnz .Ltui_rc_cp
    mov eax, 32
.Ltui_rc_cp:
    cmp eax, 128
    jae .Ltui_rc_cp2
    call .Ltui_putc
    jmp .Ltui_rc_next
.Ltui_rc_cp2:
    cmp eax, 2048
    jae .Ltui_rc_cp3
    mov edx, eax
    shr edx, 6
    or edx, 192
    push rax
    mov al, dl
    call .Ltui_putc
    pop rax
    and eax, 63
    or eax, 128
    call .Ltui_putc
    jmp .Ltui_rc_next
.Ltui_rc_cp3:
    cmp eax, 65536
    jae .Ltui_rc_cp4
    mov edx, eax
    shr edx, 12
    or edx, 224
    push rax
    mov al, dl
    call .Ltui_putc
    pop rax
    push rax
    shr eax, 6
    and eax, 63
    or eax, 128
    call .Ltui_putc
    pop rax
    and eax, 63
    or eax, 128
    call .Ltui_putc
    jmp .Ltui_rc_next
.Ltui_rc_cp4:
    mov edx, eax
    shr edx, 18
    or edx, 240
    push rax
    mov al, dl
    call .Ltui_putc
    pop rax
    push rax
    shr eax, 12
    and eax, 63
    or eax, 128
    call .Ltui_putc
    pop rax
    push rax
    shr eax, 6
    and eax, 63
    or eax, 128
    call .Ltui_putc
    pop rax
    and eax, 63
    or eax, 128
    call .Ltui_putc
.Ltui_rc_next:
    inc r15
    mov rax, [rbp-104]
    inc rax
    cmp rax, [r12+8]
    jb .Ltui_rc_x_keep
    xor eax, eax
.Ltui_rc_x_keep:
    mov [rbp-104], rax
    jmp .Ltui_rc_loop
.Ltui_rc_end:
    cmp qword ptr [rbp-56], 0
    je .Ltui_rc_cursor
    lea rsi, [rip + .Ltui_reset]
    mov edx, 4
    call .Ltui_puts
.Ltui_rc_cursor:
    cmp qword ptr [r12+4248], 0
    jl .Ltui_rc_commit
    lea rsi, [rip + .Ltui_csi]
    mov edx, 2
    call .Ltui_puts
    mov rax, [r12+4240]
    inc rax
    call .Ltui_putdec
    mov al, 59
    call .Ltui_putc
    mov rax, [r12+4232]
    inc rax
    call .Ltui_putdec
    mov al, 72
    call .Ltui_putc
    cmp qword ptr [r12+4248], 0
    je .Ltui_rc_cur_hide
    lea rsi, [rip + .Ltui_cur_show]
    mov edx, 6
    call .Ltui_puts
    jmp .Ltui_rc_commit
.Ltui_rc_cur_hide:
    lea rsi, [rip + .Ltui_cur_hide]
    mov edx, 6
    call .Ltui_puts
.Ltui_rc_commit:
    test r13, r13
    jz .Ltui_rc_ret
    mov rsi, [r12+24]
    mov rdi, [r12+32]
    mov rcx, rbx
    shl rcx, 4
    cld
    rep movsb
.Ltui_rc_ret:
    mov rax, r14
    add rsp, 80
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret
.Ltui_winch_handler:
    push rax
    push rcx
    lea rax, [rip + sa_tui_slots]
    xor ecx, ecx
.Ltui_wh_loop:
    cmp ecx, 16
    jae .Ltui_wh_done
    cmp qword ptr [rax+40], 0
    je .Ltui_wh_next
    mov qword ptr [rax+4256], 1
.Ltui_wh_next:
    add rax, 8192
    inc ecx
    jmp .Ltui_wh_loop
.Ltui_wh_done:
    pop rcx
    pop rax
    ret
.Ltui_winch_restorer:
    mov eax, 15
    syscall
    ud2
.Ltui_winch_install:
    sub rsp, 32
    lea rax, [rip + .Ltui_winch_handler]
    mov [rsp], rax
    mov qword ptr [rsp+8], 67108864
    lea rax, [rip + .Ltui_winch_restorer]
    mov [rsp+16], rax
    mov qword ptr [rsp+24], 0
    mov edi, 28
    mov rsi, rsp
    xor edx, edx
    mov r10d, 8
    mov eax, 13
    syscall
    add rsp, 32
    ret
.Ltui_winch_restore:
    lea rax, [rip + sa_tui_slots]
    xor ecx, ecx
.Ltui_wr_loop:
    cmp ecx, 16
    jae .Ltui_wr_default
    cmp qword ptr [rax+40], 0
    jne .Ltui_wr_keep
    add rax, 8192
    inc ecx
    jmp .Ltui_wr_loop
.Ltui_wr_keep:
    ret
.Ltui_wr_default:
    sub rsp, 32
    mov qword ptr [rsp], 0
    mov qword ptr [rsp+8], 0
    mov qword ptr [rsp+16], 0
    mov qword ptr [rsp+24], 0
    mov edi, 28
    mov rsi, rsp
    xor edx, edx
    mov r10d, 8
    mov eax, 13
    syscall
    add rsp, 32
    ret
.Ltui_leave_slot:
    push r12
    push r13
    mov r12, rdi
    xor r13d, r13d
    cmp qword ptr [r12+40], 0
    je .Ltui_ls_ret
    mov qword ptr [r12+40], 0
    mov edi, 1
    lea rsi, [rip + .Ltui_leave_seq]
    mov edx, 38
    call .Ltui_write_all
    test eax, eax
    jz .Ltui_ls_restore
    mov r13d, 6
.Ltui_ls_restore:
    xor edi, edi
    mov esi, 21508
    lea rdx, [r12+56]
    mov eax, 16
    syscall
    test rax, rax
    jz .Ltui_ls_winch
    mov r13d, 6
.Ltui_ls_winch:
    call .Ltui_winch_restore
.Ltui_ls_ret:
    mov eax, r13d
    pop r13
    pop r12
    ret
.Ltui_consume:
    mov rax, [rdi+48]
    sub rax, rsi
    mov [rdi+48], rax
    lea rcx, [rdi+128]
    lea rdx, [rcx+rsi]
    xor r8d, r8d
.Ltui_consume_loop:
    cmp r8, rax
    jae .Ltui_consume_done
    mov r9b, [rdx+r8]
    mov [rcx+r8], r9b
    inc r8
    jmp .Ltui_consume_loop
.Ltui_consume_done:
    ret

.Ltui_utf8:
    movzx eax, byte ptr [rsi]
    cmp eax, 128
    jae .Ltui_u2
    mov ecx, 1
    ret
.Ltui_u2:
    mov r8d, eax
    and r8d, 224
    cmp r8d, 192
    jne .Ltui_u3
    cmp rdx, 2
    jb .Ltui_u_bad
    movzx r8d, byte ptr [rsi+1]
    mov r9d, r8d
    and r9d, 192
    cmp r9d, 128
    jne .Ltui_u_bad
    and eax, 31
    shl eax, 6
    and r8d, 63
    or eax, r8d
    mov ecx, 2
    ret
.Ltui_u3:
    mov r8d, eax
    and r8d, 240
    cmp r8d, 224
    jne .Ltui_u4
    cmp rdx, 3
    jb .Ltui_u_bad
    movzx r8d, byte ptr [rsi+1]
    mov r9d, r8d
    and r9d, 192
    cmp r9d, 128
    jne .Ltui_u_bad
    movzx r9d, byte ptr [rsi+2]
    mov ecx, r9d
    and ecx, 192
    cmp ecx, 128
    jne .Ltui_u_bad
    and eax, 15
    shl eax, 12
    and r8d, 63
    shl r8d, 6
    or eax, r8d
    and r9d, 63
    or eax, r9d
    mov ecx, 3
    ret
.Ltui_u4:
    mov r8d, eax
    and r8d, 248
    cmp r8d, 240
    jne .Ltui_u_bad
    cmp rdx, 4
    jb .Ltui_u_bad
    movzx r8d, byte ptr [rsi+1]
    mov ecx, r8d
    and ecx, 192
    cmp ecx, 128
    jne .Ltui_u_bad
    movzx r9d, byte ptr [rsi+2]
    mov ecx, r9d
    and ecx, 192
    cmp ecx, 128
    jne .Ltui_u_bad
    push rbx
    movzx ebx, byte ptr [rsi+3]
    mov ecx, ebx
    and ecx, 192
    cmp ecx, 128
    jne .Ltui_u4_bad
    and eax, 7
    shl eax, 18
    and r8d, 63
    shl r8d, 12
    or eax, r8d
    and r9d, 63
    shl r9d, 6
    or eax, r9d
    and ebx, 63
    or eax, ebx
    pop rbx
    mov ecx, 4
    ret
.Ltui_u4_bad:
    pop rbx
.Ltui_u_bad:
    movzx eax, byte ptr [rsi]
    mov ecx, 1
    ret

.Ltui_parse:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 72
    mov r12, rdi
    mov r13, rsi
    xor eax, eax
    mov [r13], rax
    mov [r13+8], rax
    mov [r13+16], rax
    mov [r13+24], rax
    mov r14, [r12+48]
    test r14, r14
    jz .Ltui_p_none
    lea rbx, [r12+128]
    cmp byte ptr [rbx], 27
    je .Ltui_p_esc
    mov rsi, rbx
    mov rdx, r14
    call .Ltui_utf8
    cmp ecx, 1
    jne .Ltui_p_key
    movzx edx, byte ptr [rbx]
    cmp edx, 192
    jb .Ltui_p_key
    cmp r14, 4
    jae .Ltui_p_key
    mov r8d, edx
    and r8d, 224
    cmp r8d, 192
    je .Ltui_p_need2
    mov r8d, edx
    and r8d, 240
    cmp r8d, 224
    je .Ltui_p_need3
    mov r8d, edx
    and r8d, 248
    cmp r8d, 240
    jne .Ltui_p_key
    cmp r14, 4
    jb .Ltui_p_none
    jmp .Ltui_p_key
.Ltui_p_need2:
    cmp r14, 2
    jb .Ltui_p_none
    jmp .Ltui_p_key
.Ltui_p_need3:
    cmp r14, 3
    jb .Ltui_p_none
.Ltui_p_key:
    mov [rbp-48], rax
    mov rsi, rcx
    mov rdi, r12
    call .Ltui_consume
    mov dword ptr [r13], 1
    mov rax, [rbp-48]
    mov [r13+4], eax
    cmp eax, 1
    jb .Ltui_p_done
    cmp eax, 26
    ja .Ltui_p_done
    cmp eax, 9
    je .Ltui_p_done
    cmp eax, 13
    je .Ltui_p_done
    mov dword ptr [r13+16], 4
    jmp .Ltui_p_done
.Ltui_p_esc:
    cmp r14, 1
    jne .Ltui_p_esc2
    mov rdi, r12
    mov esi, 1
    call .Ltui_consume
    mov dword ptr [r13], 1
    mov dword ptr [r13+4], 27
    jmp .Ltui_p_done
.Ltui_p_esc2:
    cmp byte ptr [rbx+1], 91
    je .Ltui_p_csi
    cmp byte ptr [rbx+1], 79
    je .Ltui_p_ss3
    lea rsi, [rbx+1]
    lea rdx, [r14-1]
    call .Ltui_utf8
    mov [rbp-48], rax
    lea rsi, [rcx+1]
    mov rdi, r12
    call .Ltui_consume
    mov dword ptr [r13], 1
    mov rax, [rbp-48]
    mov [r13+4], eax
    mov dword ptr [r13+16], 2
    jmp .Ltui_p_done
.Ltui_p_ss3:
    cmp r14, 3
    jb .Ltui_p_none
    movzx eax, byte ptr [rbx+2]
    mov [rbp-48], rax
    mov rdi, r12
    mov esi, 3
    call .Ltui_consume
    mov rax, [rbp-48]
    xor ecx, ecx
    cmp eax, 65
    je .Ltui_p_ss3_up
    cmp eax, 66
    je .Ltui_p_ss3_down
    cmp eax, 67
    je .Ltui_p_ss3_right
    cmp eax, 68
    je .Ltui_p_ss3_left
    cmp eax, 72
    je .Ltui_p_ss3_home
    cmp eax, 70
    je .Ltui_p_ss3_end
    cmp eax, 80
    je .Ltui_p_ss3_f1
    cmp eax, 81
    je .Ltui_p_ss3_f2
    cmp eax, 82
    je .Ltui_p_ss3_f3
    cmp eax, 83
    je .Ltui_p_ss3_f4
    jmp .Ltui_p_done
.Ltui_p_ss3_up:
    mov ecx, 1001
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_down:
    mov ecx, 1002
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_right:
    mov ecx, 1003
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_left:
    mov ecx, 1004
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_home:
    mov ecx, 1005
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_end:
    mov ecx, 1006
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_f1:
    mov ecx, 1011
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_f2:
    mov ecx, 1012
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_f3:
    mov ecx, 1013
    jmp .Ltui_p_ss3_set
.Ltui_p_ss3_f4:
    mov ecx, 1014
.Ltui_p_ss3_set:
    mov dword ptr [r13], 1
    mov [r13+4], ecx
    jmp .Ltui_p_done
.Ltui_p_csi:
    mov r15d, 2
.Ltui_p_csi_params:
    cmp r15, r14
    jae .Ltui_p_none
    movzx eax, byte ptr [rbx+r15]
    cmp eax, 48
    jb .Ltui_p_csi_inter
    cmp eax, 63
    ja .Ltui_p_csi_inter
    inc r15
    jmp .Ltui_p_csi_params
.Ltui_p_csi_inter:
    mov [rbp-56], r15
.Ltui_p_csi_inter_loop:
    cmp r15, r14
    jae .Ltui_p_none
    movzx eax, byte ptr [rbx+r15]
    cmp eax, 32
    jb .Ltui_p_csi_final
    cmp eax, 47
    ja .Ltui_p_csi_final
    inc r15
    jmp .Ltui_p_csi_inter_loop
.Ltui_p_csi_final:
    movzx eax, byte ptr [rbx+r15]
    mov [rbp-64], rax
    mov qword ptr [rbp-72], 0
    mov qword ptr [rbp-80], 0
    mov qword ptr [rbp-88], 0
    mov qword ptr [rbp-96], 0
    mov ecx, 2
    cmp qword ptr [rbp-56], 2
    je .Ltui_p_csi_nums_done
    cmp byte ptr [rbx+2], 60
    jne .Ltui_p_csi_nums
    mov qword ptr [rbp-96], 1
    mov ecx, 3
.Ltui_p_csi_nums:
    xor r8d, r8d
.Ltui_p_csi_num_loop:
    cmp rcx, [rbp-56]
    jae .Ltui_p_csi_num_store
    movzx eax, byte ptr [rbx+rcx]
    cmp eax, 59
    je .Ltui_p_csi_num_store
    cmp eax, 48
    jb .Ltui_p_csi_num_next
    cmp eax, 57
    ja .Ltui_p_csi_num_next
    sub eax, 48
    mov rdx, [rbp-72]
    cmp r8d, 0
    je .Ltui_p_csi_acc
    mov rdx, [rbp-80]
    cmp r8d, 1
    je .Ltui_p_csi_acc
    mov rdx, [rbp-88]
.Ltui_p_csi_acc:
    imul rdx, rdx, 10
    add rdx, rax
    cmp r8d, 0
    je .Ltui_p_csi_acc0
    cmp r8d, 1
    je .Ltui_p_csi_acc1
    mov [rbp-88], rdx
    jmp .Ltui_p_csi_num_next
.Ltui_p_csi_acc0:
    mov [rbp-72], rdx
    jmp .Ltui_p_csi_num_next
.Ltui_p_csi_acc1:
    mov [rbp-80], rdx
.Ltui_p_csi_num_next:
    inc rcx
    jmp .Ltui_p_csi_num_loop
.Ltui_p_csi_num_store:
    inc r8d
    cmp r8d, 3
    jae .Ltui_p_csi_nums_done
    cmp rcx, [rbp-56]
    jae .Ltui_p_csi_nums_done
    inc rcx
    jmp .Ltui_p_csi_num_loop
.Ltui_p_csi_nums_done:
    lea rsi, [r15+1]
    mov rdi, r12
    call .Ltui_consume
    cmp qword ptr [rbp-96], 0
    je .Ltui_p_csi_key
    cmp qword ptr [rbp-64], 77
    je .Ltui_p_mouse
    cmp qword ptr [rbp-64], 109
    je .Ltui_p_mouse
    jmp .Ltui_p_csi_key
.Ltui_p_mouse:
    mov dword ptr [r13], 2
    mov rax, [rbp-72]
    xor ecx, ecx
    test eax, 4
    jz .Ltui_p_m1
    or ecx, 1
.Ltui_p_m1:
    test eax, 8
    jz .Ltui_p_m2
    or ecx, 2
.Ltui_p_m2:
    test eax, 16
    jz .Ltui_p_m3
    or ecx, 4
.Ltui_p_m3:
    mov [r13+16], ecx
    test eax, 64
    jz .Ltui_p_mbtn
    mov ecx, eax
    and ecx, 1
    add ecx, 64
    mov [r13+20], ecx
    jmp .Ltui_p_mcode
.Ltui_p_mbtn:
    mov ecx, eax
    and ecx, 3
    mov [r13+20], ecx
.Ltui_p_mcode:
    cmp qword ptr [rbp-64], 109
    je .Ltui_p_mrel
    test eax, 32
    jnz .Ltui_p_mmotion
    mov dword ptr [r13+4], 1
    jmp .Ltui_p_mxy
.Ltui_p_mrel:
    mov dword ptr [r13+4], 0
    jmp .Ltui_p_mxy
.Ltui_p_mmotion:
    mov dword ptr [r13+4], 2
.Ltui_p_mxy:
    mov rax, [rbp-80]
    dec rax
    cmp rax, 0
    jge .Ltui_p_mx
    xor eax, eax
.Ltui_p_mx:
    mov [r13+8], eax
    mov rax, [rbp-88]
    dec rax
    cmp rax, 0
    jge .Ltui_p_my
    xor eax, eax
.Ltui_p_my:
    mov [r13+12], eax
    jmp .Ltui_p_done
.Ltui_p_csi_key:
    mov rax, [rbp-80]
    cmp rax, 1
    jbe .Ltui_p_ck_mods0
    dec rax
    and eax, 7
    mov [rbp-104], rax
    jmp .Ltui_p_ck_code
.Ltui_p_ck_mods0:
    mov qword ptr [rbp-104], 0
.Ltui_p_ck_code:
    mov rax, [rbp-64]
    xor ecx, ecx
    cmp eax, 65
    je .Ltui_p_ck_up
    cmp eax, 66
    je .Ltui_p_ck_down
    cmp eax, 67
    je .Ltui_p_ck_right
    cmp eax, 68
    je .Ltui_p_ck_left
    cmp eax, 72
    je .Ltui_p_ck_home
    cmp eax, 70
    je .Ltui_p_ck_end
    cmp eax, 90
    je .Ltui_p_ck_backtab
    cmp eax, 126
    je .Ltui_p_ck_tilde
    cmp eax, 116
    je .Ltui_p_ck_resize
    jmp .Ltui_p_done
.Ltui_p_ck_up:
    mov ecx, 1001
    jmp .Ltui_p_ck_set
.Ltui_p_ck_down:
    mov ecx, 1002
    jmp .Ltui_p_ck_set
.Ltui_p_ck_right:
    mov ecx, 1003
    jmp .Ltui_p_ck_set
.Ltui_p_ck_left:
    mov ecx, 1004
    jmp .Ltui_p_ck_set
.Ltui_p_ck_home:
    mov ecx, 1005
    jmp .Ltui_p_ck_set
.Ltui_p_ck_end:
    mov ecx, 1006
    jmp .Ltui_p_ck_set
.Ltui_p_ck_backtab:
    mov ecx, 1023
    mov rax, [rbp-104]
    or eax, 1
    mov [rbp-104], rax
    jmp .Ltui_p_ck_set
.Ltui_p_ck_resize:
    cmp qword ptr [rbp-72], 8
    jne .Ltui_p_done
    cmp qword ptr [rbp-80], 0
    je .Ltui_p_done
    cmp qword ptr [rbp-88], 0
    je .Ltui_p_done
    mov dword ptr [r13], 3
    mov rax, [rbp-88]
    cmp rax, 512
    jbe .Ltui_p_rsz_x
    mov eax, 512
.Ltui_p_rsz_x:
    mov [r13+8], eax
    mov rax, [rbp-80]
    cmp rax, 256
    jbe .Ltui_p_rsz_y
    mov eax, 256
.Ltui_p_rsz_y:
    mov [r13+12], eax
    jmp .Ltui_p_done
.Ltui_p_ck_tilde:
    mov rax, [rbp-72]
    cmp rax, 1
    je .Ltui_p_ck_home
    cmp rax, 7
    je .Ltui_p_ck_home
    cmp rax, 2
    je .Ltui_p_ck_ins
    cmp rax, 3
    je .Ltui_p_ck_del
    cmp rax, 4
    je .Ltui_p_ck_end
    cmp rax, 8
    je .Ltui_p_ck_end
    cmp rax, 5
    je .Ltui_p_ck_pgup
    cmp rax, 6
    je .Ltui_p_ck_pgdn
    cmp rax, 11
    je .Ltui_p_ck_f1
    cmp rax, 12
    je .Ltui_p_ck_f2
    cmp rax, 13
    je .Ltui_p_ck_f3
    cmp rax, 14
    je .Ltui_p_ck_f4
    cmp rax, 15
    je .Ltui_p_ck_f5
    cmp rax, 17
    je .Ltui_p_ck_f6
    cmp rax, 18
    je .Ltui_p_ck_f7
    cmp rax, 19
    je .Ltui_p_ck_f8
    cmp rax, 20
    je .Ltui_p_ck_f9
    cmp rax, 21
    je .Ltui_p_ck_f10
    cmp rax, 23
    je .Ltui_p_ck_f11
    cmp rax, 24
    je .Ltui_p_ck_f12
    cmp rax, 200
    je .Ltui_p_paste_on
    cmp rax, 201
    je .Ltui_p_paste_off
    jmp .Ltui_p_done
.Ltui_p_paste_on:
    mov dword ptr [r13], 5
    jmp .Ltui_p_done
.Ltui_p_paste_off:
    mov dword ptr [r13], 6
    jmp .Ltui_p_done
.Ltui_p_ck_ins:
    mov ecx, 1009
    jmp .Ltui_p_ck_set
.Ltui_p_ck_del:
    mov ecx, 1010
    jmp .Ltui_p_ck_set
.Ltui_p_ck_pgup:
    mov ecx, 1007
    jmp .Ltui_p_ck_set
.Ltui_p_ck_pgdn:
    mov ecx, 1008
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f1:
    mov ecx, 1011
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f2:
    mov ecx, 1012
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f3:
    mov ecx, 1013
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f4:
    mov ecx, 1014
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f5:
    mov ecx, 1015
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f6:
    mov ecx, 1016
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f7:
    mov ecx, 1017
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f8:
    mov ecx, 1018
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f9:
    mov ecx, 1019
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f10:
    mov ecx, 1020
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f11:
    mov ecx, 1021
    jmp .Ltui_p_ck_set
.Ltui_p_ck_f12:
    mov ecx, 1022
.Ltui_p_ck_set:
    mov dword ptr [r13], 1
    mov [r13+4], ecx
    mov rax, [rbp-104]
    mov [r13+16], eax
.Ltui_p_done:
    mov eax, 1
    jmp .Ltui_p_ret
.Ltui_p_none:
    xor eax, eax
.Ltui_p_ret:
    add rsp, 72
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret|} ]

let sec_supported =
  [ {|sa_std_tui_supported:
    test rdi, rdi
    jz .Ltui_sup_bad
    mov dword ptr [rdi], 191
    xor eax, eax
    ret
.Ltui_sup_bad:
    mov eax, 1
    ret|} ]

let sec_create =
  [ {|sa_std_tui_create:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov r12, rdi
    mov r13, rsi
    mov r14, rdx
    test r14, r14
    jz .Ltui_create_bad
    mov qword ptr [r14], 0
    cmp r12, 1
    jb .Ltui_create_bad
    cmp r12, 512
    ja .Ltui_create_bad
    cmp r13, 1
    jb .Ltui_create_bad
    cmp r13, 256
    ja .Ltui_create_bad
    xor ebx, ebx
.Ltui_create_scan:
    cmp ebx, 16
    jae .Ltui_create_full
    mov eax, ebx
    shl rax, 13
    lea r15, [rip + sa_tui_slots]
    add r15, rax
    cmp qword ptr [r15], 0
    je .Ltui_create_found
    inc ebx
    jmp .Ltui_create_scan
.Ltui_create_found:
    mov rdi, r12
    mov rsi, r13
    call .Ltui_alloc_cells
    test rax, rax
    jz .Ltui_create_io
    mov [r15+24], rax
    mov rcx, r12
    imul rcx, r13
    shl rcx, 4
    add rcx, rax
    mov [r15+32], rcx
    mov rdi, rax
    mov rsi, r12
    imul rsi, r13
    call .Ltui_init_cells
    mov [r15+8], r12
    mov [r15+16], r13
    mov qword ptr [r15+40], 0
    mov qword ptr [r15+48], 0
    mov qword ptr [r15+4248], -1
    mov qword ptr [r15+4256], 0
    mov qword ptr [r15+4264], 0
    mov qword ptr [r15+4272], 0
    lea rax, [rip + sa_tui_next]
    inc qword ptr [rax]
    mov rax, [rax]
    shl rax, 4
    lea rax, [rax+rbx+1]
    mov [r15], rax
    mov [r14], rax
    xor eax, eax
    jmp .Ltui_create_ret
.Ltui_create_bad:
    mov eax, 1
    jmp .Ltui_create_ret
.Ltui_create_full:
    mov eax, 5
    jmp .Ltui_create_ret
.Ltui_create_io:
    mov eax, 6
.Ltui_create_ret:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret|} ]

let sec_destroy =
  [ {|sa_std_tui_destroy:
    push r12
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_destroy_bad
    mov r12, rax
    mov rdi, rax
    call .Ltui_leave_slot
    mov rsi, [r12+8]
    imul rsi, [r12+16]
    shl rsi, 5
    mov rdi, [r12+24]
    mov eax, 11
    syscall
    mov rdi, [r12+4264]
    test rdi, rdi
    jz .Ltui_destroy_noscratch
    mov rsi, [r12+4272]
    mov eax, 11
    syscall
.Ltui_destroy_noscratch:
    mov qword ptr [r12+4264], 0
    mov qword ptr [r12+4272], 0
    mov qword ptr [r12], 0
    mov qword ptr [r12+24], 0
    mov qword ptr [r12+32], 0
    mov qword ptr [r12+48], 0
    mov qword ptr [r12+4256], 0
    xor eax, eax
    pop r12
    ret
.Ltui_destroy_bad:
    mov eax, 2
    pop r12
    ret|} ]

let sec_enter =
  [ {|sa_std_tui_enter:
    push r12
    push r13
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_enter_bad
    mov r12, rax
    cmp qword ptr [r12+40], 0
    jne .Ltui_enter_ok
    xor edi, edi
    mov esi, 21505
    lea rdx, [r12+56]
    mov eax, 16
    syscall
    test rax, rax
    jnz .Ltui_enter_errno
    sub rsp, 64
    lea rsi, [r12+56]
    mov rdi, rsp
    mov ecx, 36
    cld
    rep movsb
    and dword ptr [rsp], -5612
    and dword ptr [rsp+4], -2
    and dword ptr [rsp+8], -305
    or dword ptr [rsp+8], 176
    and dword ptr [rsp+12], -32780
    mov byte ptr [rsp+22], 0
    mov byte ptr [rsp+23], 1
    xor edi, edi
    mov esi, 21508
    mov rdx, rsp
    mov eax, 16
    syscall
    add rsp, 64
    test rax, rax
    jnz .Ltui_enter_errno
    mov edi, 1
    lea rsi, [rip + .Ltui_enter_seq]
    mov edx, 45
    call .Ltui_write_all
    test eax, eax
    jnz .Ltui_enter_write_fail
    mov qword ptr [r12+40], 1
    call .Ltui_winch_install
    mov rdi, r12
    call .Ltui_fill_prev
.Ltui_enter_ok:
    xor eax, eax
    jmp .Ltui_enter_ret
.Ltui_enter_write_fail:
    xor edi, edi
    mov esi, 21508
    lea rdx, [r12+56]
    mov eax, 16
    syscall
    mov eax, 6
    jmp .Ltui_enter_ret
.Ltui_enter_errno:
    cmp rax, -25
    je .Ltui_enter_notty
    mov eax, 6
    jmp .Ltui_enter_ret
.Ltui_enter_notty:
    mov eax, 8
    jmp .Ltui_enter_ret
.Ltui_enter_bad:
    mov eax, 2
.Ltui_enter_ret:
    pop r13
    pop r12
    ret|} ]

let sec_leave =
  [ {|sa_std_tui_leave:
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_leave_bad
    mov rdi, rax
    jmp .Ltui_leave_slot
.Ltui_leave_bad:
    mov eax, 2
    ret|} ]

let sec_resize =
  [ {|sa_std_tui_resize:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 24
    mov r13, rsi
    mov r14, rdx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_resize_bad
    mov r12, rax
    cmp r13, 1
    jb .Ltui_resize_inv
    cmp r13, 512
    ja .Ltui_resize_inv
    cmp r14, 1
    jb .Ltui_resize_inv
    cmp r14, 256
    ja .Ltui_resize_inv
    mov rdi, r13
    mov rsi, r14
    call .Ltui_alloc_cells
    test rax, rax
    jz .Ltui_resize_io
    mov r15, rax
    mov rdi, rax
    mov rsi, r13
    imul rsi, r14
    call .Ltui_init_cells
    mov rax, [r12+8]
    cmp rax, r13
    cmova rax, r13
    mov [rbp-48], rax
    mov rax, [r12+16]
    cmp rax, r14
    cmova rax, r14
    mov [rbp-56], rax
    xor ebx, ebx
.Ltui_resize_y:
    cmp rbx, [rbp-56]
    jae .Ltui_resize_copied
    xor ecx, ecx
.Ltui_resize_x:
    cmp rcx, [rbp-48]
    jae .Ltui_resize_ynext
    mov rax, rbx
    imul rax, [r12+8]
    add rax, rcx
    shl rax, 4
    mov rdx, [r12+24]
    mov r8, [rdx+rax]
    mov r9, [rdx+rax+8]
    mov rax, rbx
    imul rax, r13
    add rax, rcx
    shl rax, 4
    mov [r15+rax], r8
    mov [r15+rax+8], r9
    inc rcx
    jmp .Ltui_resize_x
.Ltui_resize_ynext:
    inc rbx
    jmp .Ltui_resize_y
.Ltui_resize_copied:
    mov rsi, [r12+8]
    imul rsi, [r12+16]
    shl rsi, 5
    mov rdi, [r12+24]
    mov eax, 11
    syscall
    mov [r12+24], r15
    mov rax, r13
    imul rax, r14
    shl rax, 4
    add rax, r15
    mov [r12+32], rax
    mov [r12+8], r13
    mov [r12+16], r14
    xor eax, eax
    jmp .Ltui_resize_ret
.Ltui_resize_bad:
    mov eax, 2
    jmp .Ltui_resize_ret
.Ltui_resize_inv:
    mov eax, 1
    jmp .Ltui_resize_ret
.Ltui_resize_io:
    mov eax, 6
.Ltui_resize_ret:
    add rsp, 24
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret|} ]

let sec_size =
  [ {|sa_std_tui_size:
    push r12
    push r13
    mov r12, rsi
    mov r13, rdx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_size_bad
    test r12, r12
    jz .Ltui_size_inv
    test r13, r13
    jz .Ltui_size_inv
    mov rcx, [rax+8]
    mov [r12], rcx
    mov rcx, [rax+16]
    mov [r13], rcx
    xor eax, eax
    jmp .Ltui_size_ret
.Ltui_size_bad:
    mov eax, 2
    jmp .Ltui_size_ret
.Ltui_size_inv:
    mov eax, 1
.Ltui_size_ret:
    pop r13
    pop r12
    ret|} ]

let sec_clear =
  [ {|sa_std_tui_clear:
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_clear_bad
    mov rdi, rax
    call .Ltui_fill_cur
    xor eax, eax
    ret
.Ltui_clear_bad:
    mov eax, 2
    ret|} ]

let sec_invalidate =
  [ {|sa_std_tui_invalidate:
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_inv_bad
    mov rdi, rax
    call .Ltui_fill_prev
    xor eax, eax
    ret
.Ltui_inv_bad:
    mov eax, 2
    ret|} ]

let sec_set_cell =
  [ {|sa_std_tui_set_cell:
    push rbp
    mov rbp, rsp
    push r12
    push r13
    push r14
    push r15
    mov r12, rsi
    mov r13, rdx
    mov r14d, ecx
    mov r15d, r8d
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_sc_bad
    cmp r12, [rax+8]
    jae .Ltui_sc_range
    cmp r13, [rax+16]
    jae .Ltui_sc_range
    cmp r14d, 1114111
    ja .Ltui_sc_inv
    cmp r14d, 55296
    jb .Ltui_sc_ok
    cmp r14d, 57343
    jbe .Ltui_sc_inv
.Ltui_sc_ok:
    test r14d, r14d
    jnz .Ltui_sc_cp
    mov r14d, 32
.Ltui_sc_cp:
    mov rcx, r13
    imul rcx, [rax+8]
    add rcx, r12
    shl rcx, 4
    add rcx, [rax+24]
    mov [rcx], r14d
    mov [rcx+4], r15d
    mov edx, r9d
    mov [rcx+8], edx
    mov edx, [rbp+16]
    and edx, 127
    mov [rcx+12], edx
    xor eax, eax
    jmp .Ltui_sc_ret
.Ltui_sc_bad:
    mov eax, 2
    jmp .Ltui_sc_ret
.Ltui_sc_range:
    mov eax, 3
    jmp .Ltui_sc_ret
.Ltui_sc_inv:
    mov eax, 1
.Ltui_sc_ret:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbp
    ret|} ]

let sec_write_text =
  [ {|sa_std_tui_write_text:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 72
    mov [rbp-48], rsi
    mov [rbp-56], rdx
    mov [rbp-64], rcx
    mov [rbp-72], r8
    mov [rbp-80], r9
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_wt_bad
    mov r12, rax
    mov rax, [rbp+32]
    test rax, rax
    jz .Ltui_wt_inv
    mov qword ptr [rax], 0
    mov rax, [rbp-48]
    cmp rax, [r12+8]
    jae .Ltui_wt_range
    mov rax, [rbp-56]
    cmp rax, [r12+16]
    jae .Ltui_wt_range
    cmp qword ptr [rbp-72], 0
    jl .Ltui_wt_inv
    cmp qword ptr [rbp-72], 1048576
    ja .Ltui_wt_inv
    cmp qword ptr [rbp-72], 0
    je .Ltui_wt_go
    cmp qword ptr [rbp-64], 0
    je .Ltui_wt_inv
.Ltui_wt_go:
    mov r13, [rbp-48]
    mov r14, [rbp-56]
    xor r15d, r15d
    xor ebx, ebx
.Ltui_wt_loop:
    cmp rbx, [rbp-72]
    jae .Ltui_wt_done
    mov rsi, [rbp-64]
    add rsi, rbx
    mov rdx, [rbp-72]
    sub rdx, rbx
    call .Ltui_utf8
    add rbx, rcx
    cmp eax, 10
    je .Ltui_wt_nl
    cmp eax, 13
    je .Ltui_wt_cr
    cmp eax, 32
    jb .Ltui_wt_loop
    cmp eax, 127
    je .Ltui_wt_loop
    cmp r13, [r12+8]
    jae .Ltui_wt_done
    mov [rbp-88], rax
    mov rax, r14
    imul rax, [r12+8]
    add rax, r13
    shl rax, 4
    add rax, [r12+24]
    mov rcx, [rbp-88]
    mov [rax], ecx
    mov rcx, [rbp-80]
    mov [rax+4], ecx
    mov rcx, [rbp+16]
    mov [rax+8], ecx
    mov ecx, [rbp+24]
    and ecx, 127
    mov [rax+12], ecx
    inc r13
    inc r15
    jmp .Ltui_wt_loop
.Ltui_wt_nl:
    mov r13, [rbp-48]
    inc r14
    cmp r14, [r12+16]
    jae .Ltui_wt_done
    jmp .Ltui_wt_loop
.Ltui_wt_cr:
    mov r13, [rbp-48]
    jmp .Ltui_wt_loop
.Ltui_wt_done:
    mov rax, [rbp+32]
    mov [rax], r15
    xor eax, eax
    jmp .Ltui_wt_ret
.Ltui_wt_bad:
    mov eax, 2
    jmp .Ltui_wt_ret
.Ltui_wt_inv:
    mov eax, 1
    jmp .Ltui_wt_ret
.Ltui_wt_range:
    mov eax, 3
.Ltui_wt_ret:
    add rsp, 72
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret|} ]

let sec_render =
  [ {|sa_std_tui_render:
    push r12
    push r13
    push r14
    push r15
    mov r13, rsi
    mov r14, rdx
    mov r15, rcx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_render_bad
    mov r12, rax
    test r15, r15
    jz .Ltui_render_inv
    mov rdi, r12
    xor esi, esi
    call .Ltui_render_core
    mov [r15], rax
    cmp r14, rax
    jl .Ltui_render_trunc
    test rax, rax
    jz .Ltui_render_write
    test r13, r13
    jz .Ltui_render_inv
.Ltui_render_write:
    mov rdi, r12
    mov rsi, r13
    test rsi, rsi
    jnz .Ltui_render_go
    lea rsi, [rip + .Ltui_csi]
.Ltui_render_go:
    call .Ltui_render_core
    xor eax, eax
    jmp .Ltui_render_ret
.Ltui_render_bad:
    mov eax, 2
    jmp .Ltui_render_ret
.Ltui_render_inv:
    mov eax, 1
    jmp .Ltui_render_ret
.Ltui_render_trunc:
    mov eax, 9
.Ltui_render_ret:
    pop r15
    pop r14
    pop r13
    pop r12
    ret|} ]

(* Flush uses a persistent per-slot scratch (ptr +4264, cap +4272):
   steady-state frames do no mmap/munmap and fault no fresh pages.
   Growth doubles (64KiB floor); mmap failure keeps the old scratch
   and prev uncommitted, same as the old per-frame mmap. *)
let sec_flush =
  [ {|sa_std_tui_flush:
    push rbx
    push r12
    push r13
    push r14
    push r15
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_flush_bad
    mov r12, rax
    mov rdi, rax
    xor esi, esi
    call .Ltui_render_core
    test rax, rax
    jz .Ltui_flush_ok
    mov r13, rax
    cmp rax, [r12+4272]
    jbe .Ltui_flush_have
    mov rbx, [r12+4272]
    add rbx, rbx
    cmp rbx, r13
    jae .Ltui_flush_cap
    mov rbx, r13
.Ltui_flush_cap:
    cmp rbx, 65536
    jae .Ltui_flush_mmap
    mov ebx, 65536
.Ltui_flush_mmap:
    xor edi, edi
    mov rsi, rbx
    mov edx, 3
    mov r10d, 34
    mov r8, -1
    xor r9d, r9d
    mov eax, 9
    syscall
    cmp rax, -4095
    jae .Ltui_flush_io
    mov r14, rax
    mov rdi, [r12+4264]
    test rdi, rdi
    jz .Ltui_flush_store
    mov rsi, [r12+4272]
    mov eax, 11
    syscall
.Ltui_flush_store:
    mov [r12+4264], r14
    mov [r12+4272], rbx
.Ltui_flush_have:
    mov r14, [r12+4264]
    mov rdi, r12
    mov rsi, r14
    call .Ltui_render_core
    mov edi, 1
    mov rsi, r14
    mov rdx, r13
    call .Ltui_write_all
    test eax, eax
    jnz .Ltui_flush_io
.Ltui_flush_ok:
    xor eax, eax
    jmp .Ltui_flush_ret
.Ltui_flush_bad:
    mov eax, 2
    jmp .Ltui_flush_ret
.Ltui_flush_io:
    mov eax, 6
.Ltui_flush_ret:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ]

let sec_feed =
  [ {|sa_std_tui_feed:
    push r12
    push r13
    push r14
    mov r13, rsi
    mov r14, rdx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_feed_bad
    mov r12, rax
    cmp r14, 0
    jl .Ltui_feed_inv
    cmp r14, 1048576
    ja .Ltui_feed_inv
    test r14, r14
    jz .Ltui_feed_ok
    test r13, r13
    jz .Ltui_feed_inv
    mov rax, [r12+48]
    add rax, r14
    cmp rax, 4096
    ja .Ltui_feed_full
    lea rdi, [r12+128]
    add rdi, [r12+48]
    mov rsi, r13
    mov rcx, r14
    cld
    rep movsb
    add [r12+48], r14
.Ltui_feed_ok:
    xor eax, eax
    jmp .Ltui_feed_ret
.Ltui_feed_bad:
    mov eax, 2
    jmp .Ltui_feed_ret
.Ltui_feed_inv:
    mov eax, 1
    jmp .Ltui_feed_ret
.Ltui_feed_full:
    mov eax, 5
.Ltui_feed_ret:
    pop r14
    pop r13
    pop r12
    ret|} ]

let sec_poll_event =
  [ {|sa_std_tui_poll_event:
    push rbp
    mov rbp, rsp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 56
    mov r13d, esi
    mov r14, rdx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_poll_bad
    mov r12, rax
    test r14, r14
    jz .Ltui_poll_inv
    xor eax, eax
    mov [r14], rax
    mov [r14+8], rax
    mov [r14+16], rax
    mov [r14+24], rax
    mov qword ptr [rbp-48], -1
    cmp r13d, 0
    jl .Ltui_poll_loop
    mov edi, 1
    lea rsi, [rbp-72]
    mov eax, 228
    syscall
    mov rax, [rbp-72]
    imul rax, rax, 1000
    mov rcx, [rbp-64]
    mov rdx, rcx
    shr rdx, 20
    imul rdx, rdx, 1048576
    mov rax, rax
    mov rcx, [rbp-64]
    xor edx, edx
    mov r8d, 1000000
    mov rax, rcx
    div r8
    mov rcx, rax
    mov rax, [rbp-72]
    imul rax, rax, 1000
    add rax, rcx
    movsxd rcx, r13d
    add rax, rcx
    mov [rbp-48], rax
.Ltui_poll_loop:
    mov rdi, r12
    mov rsi, r14
    call .Ltui_parse
    test eax, eax
    jnz .Ltui_poll_ok
    cmp qword ptr [r12+4256], 0
    jne .Ltui_poll_resize
    cmp qword ptr [rbp-48], -1
    je .Ltui_poll_wait_inf
    mov edi, 1
    lea rsi, [rbp-72]
    mov eax, 228
    syscall
    mov rcx, [rbp-64]
    xor edx, edx
    mov r8d, 1000000
    mov rax, rcx
    div r8
    mov rcx, rax
    mov rax, [rbp-72]
    imul rax, rax, 1000
    add rax, rcx
    mov r15, [rbp-48]
    sub r15, rax
    cmp r15, 0
    jg .Ltui_poll_wait
    cmp qword ptr [r12+48], 0
    je .Ltui_poll_timeout
    cmp byte ptr [r12+128], 27
    jne .Ltui_poll_timeout
    mov rdi, r12
    mov esi, 1
    call .Ltui_consume
    mov dword ptr [r14], 1
    mov dword ptr [r14+4], 27
    jmp .Ltui_poll_ok
.Ltui_poll_resize:
    mov qword ptr [r12+4256], 0
    xor edi, edi
    mov esi, 21523
    lea rdx, [rbp-88]
    mov eax, 16
    syscall
    test rax, rax
    jz .Ltui_pr_check
    mov edi, 1
    mov esi, 21523
    lea rdx, [rbp-88]
    mov eax, 16
    syscall
    test rax, rax
    jnz .Ltui_pr_fallback
.Ltui_pr_check:
    movzx eax, word ptr [rbp-88]
    test eax, eax
    jz .Ltui_pr_fallback
    movzx ecx, word ptr [rbp-86]
    test ecx, ecx
    jz .Ltui_pr_fallback
    cmp ecx, 512
    jbe .Ltui_pr_cols
    mov ecx, 512
.Ltui_pr_cols:
    cmp eax, 256
    jbe .Ltui_pr_rows
    mov eax, 256
.Ltui_pr_rows:
    mov dword ptr [r14], 3
    mov [r14+8], ecx
    mov [r14+12], eax
    jmp .Ltui_poll_ok
.Ltui_pr_fallback:
    mov dword ptr [r14], 3
    mov rax, [r12+8]
    mov [r14+8], eax
    mov rax, [r12+16]
    mov [r14+12], eax
    jmp .Ltui_poll_ok
.Ltui_poll_timeout:
    xor eax, eax
    mov [r14], rax
    mov [r14+8], rax
    mov [r14+16], rax
    mov [r14+24], rax
    jmp .Ltui_poll_ok
.Ltui_poll_wait_inf:
    mov r15, -1
.Ltui_poll_wait:
    mov dword ptr [rbp-80], 0
    mov word ptr [rbp-76], 1
    mov word ptr [rbp-74], 0
    lea rdi, [rbp-80]
    mov esi, 1
    mov rdx, r15
    mov eax, 7
    syscall
    cmp rax, -4
    je .Ltui_poll_loop
    test rax, rax
    jl .Ltui_poll_io
    jz .Ltui_poll_loop
    mov rax, 4096
    sub rax, [r12+48]
    test rax, rax
    jz .Ltui_poll_flush_esc
    lea rsi, [r12+128]
    add rsi, [r12+48]
    mov rdx, rax
    xor edi, edi
    mov eax, 0
    syscall
    cmp rax, -4
    je .Ltui_poll_loop
    test rax, rax
    jl .Ltui_poll_io
    jz .Ltui_poll_eof
    add [r12+48], rax
    jmp .Ltui_poll_loop
.Ltui_poll_flush_esc:
    cmp byte ptr [r12+128], 27
    jne .Ltui_poll_io
    mov rdi, r12
    mov esi, 1
    call .Ltui_consume
    mov dword ptr [r14], 1
    mov dword ptr [r14+4], 27
    jmp .Ltui_poll_ok
.Ltui_poll_eof:
    mov dword ptr [r14], 4
.Ltui_poll_ok:
    xor eax, eax
    jmp .Ltui_poll_ret
.Ltui_poll_bad:
    mov eax, 2
    jmp .Ltui_poll_ret
.Ltui_poll_inv:
    mov eax, 1
    jmp .Ltui_poll_ret
.Ltui_poll_io:
    mov eax, 6
.Ltui_poll_ret:
    add rsp, 56
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    ret|} ]

let constants =
  [ {|.Ltui_csi: .byte 27, 91
.Ltui_sgr0: .byte 27, 91, 48
.Ltui_reset: .byte 27, 91, 48, 109
.Ltui_semi1: .ascii ";1"
.Ltui_semi2: .ascii ";2"
.Ltui_semi3: .ascii ";3"
.Ltui_semi4: .ascii ";4"
.Ltui_semi5: .ascii ";5"
.Ltui_semi7: .ascii ";7"
.Ltui_semi9: .ascii ";9"
.Ltui_fgpre: .ascii ";38;2;"
.Ltui_bgpre: .ascii ";48;2;"
.Ltui_enter_seq: .byte 27
    .ascii "[?1049h"
    .byte 27
    .ascii "[?1000h"
    .byte 27
    .ascii "[?1006h"
    .byte 27
    .ascii "[?2004h"
    .byte 27
    .ascii "[?25l"
    .byte 27
    .ascii "[2J"
    .byte 27
    .ascii "[H"
.Ltui_leave_seq: .byte 27
    .ascii "[?25h"
    .byte 27
    .ascii "[?2004l"
    .byte 27
    .ascii "[?1006l"
    .byte 27
    .ascii "[?1000l"
    .byte 27
    .ascii "[?1049l"
.Ltui_cur_show: .byte 27
    .ascii "[?25h"
.Ltui_cur_hide: .byte 27
    .ascii "[?25l"|} ]

let sec_set_cursor =
  [ {|sa_std_tui_set_cursor:
    push r12
    push r13
    push r14
    push r15
    mov r13, rsi
    mov r14, rdx
    mov r15, rcx
    call .Ltui_lookup
    test rax, rax
    jz .Ltui_cursor_bad
    mov r12, rax
    cmp r13, [r12+8]
    jae .Ltui_cursor_range
    cmp r14, [r12+16]
    jae .Ltui_cursor_range
    mov [r12+4232], r13
    mov [r12+4240], r14
    xor eax, eax
    test r15, r15
    setne al
    mov [r12+4248], rax
    xor eax, eax
    jmp .Ltui_cursor_ret
.Ltui_cursor_bad:
    mov eax, 2
    jmp .Ltui_cursor_ret
.Ltui_cursor_range:
    mov eax, 3
.Ltui_cursor_ret:
    pop r15
    pop r14
    pop r13
    pop r12
    ret|} ]

let emit_tui_asm e ~declared ~defined =
  let core_declared =
    List.exists
      (fun n -> n <> "sa_std_tui_supported" && declared n)
      tui_externs
  in
  if core_declared then List.iter e helpers;
  let sec n ls =
    if declared n && not (defined n) then List.iter e ls
  in
  sec "sa_std_tui_supported" sec_supported;
  sec "sa_std_tui_create" sec_create;
  sec "sa_std_tui_destroy" sec_destroy;
  sec "sa_std_tui_enter" sec_enter;
  sec "sa_std_tui_leave" sec_leave;
  sec "sa_std_tui_resize" sec_resize;
  sec "sa_std_tui_size" sec_size;
  sec "sa_std_tui_clear" sec_clear;
  sec "sa_std_tui_invalidate" sec_invalidate;
  sec "sa_std_tui_set_cell" sec_set_cell;
  sec "sa_std_tui_write_text" sec_write_text;
  sec "sa_std_tui_render" sec_render;
  sec "sa_std_tui_flush" sec_flush;
  sec "sa_std_tui_feed" sec_feed;
  sec "sa_std_tui_poll_event" sec_poll_event;
  sec "sa_std_tui_set_cursor" sec_set_cursor;
  if core_declared then List.iter e constants
