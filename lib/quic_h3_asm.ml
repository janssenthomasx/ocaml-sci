(* U6b HTTP/3 machine for --link=dynamic ASM output.
   Transliteration of the QI2 half of lib/quic_stubs.c.
   Layouts (own, malloc'd):
   session 96: +0 h3 +8 qc +16 is_server +24 bound +32 streams
     +40 pending arr +48 pending_len +56 pending_cap
     +64 last_error +72 handle
   stream 160: +0 id +8 headers +16 status
     +24 body(ptr,len,cap) +48 body_off +56 body_fin +64 closed
     +72 send_body +80 send_len +88 send_off
     +96 pending_in(ptr,len,cap) +120 pending_fin +128 next
   header 24: +0 name +8 value +16 next
   Handles: session 0x300000+seq, registry triple at
   sa_quic_state+1712.  nghttp3 symbol indices 45..60 in
   sa_quic_syms (see Dyn_loader_asm.quic_libs). *)

let emit e =
  let ins = List.iter e in
  let sym idx =
    e "    lea rax, [rip + sa_quic_syms]";
    e (Printf.sprintf "    call qword ptr [rax+%d]" (idx * 8))
  in
  ins
    [ {|# ---- U6b http3 machine (dynamic dlopen) ----|}
(* .Lh3_sess_of: rdi=handle -> rax ss/0 *)
; {|.Lh3_sess_of:
    mov rsi, rdi
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1712]
    mov edx, 3145728
    jmp .Lq_reg_get|}
(* .Lh3_get: rdi=ss rsi=sid -> rax stream/0 *)
; {|.Lh3_get:
    mov rax, [rdi+32]
.Lh3_get_loop:
    test rax, rax
    jz .Lh3_get_done
    cmp [rax], rsi
    je .Lh3_get_done
    mov rax, [rax+128]
    jmp .Lh3_get_loop
.Lh3_get_done:
    ret|}
(* .Lh3_ensure: rdi=ss rsi=sid -> rax stream/0 *)
; {|.Lh3_ensure:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    call .Lh3_get
    test rax, rax
    jnz .Lh3_ensure_out
    mov edi, 1
    mov esi, 160
    call calloc@PLT
    test rax, rax
    jz .Lh3_ensure_out
    mov [rax], r12
    mov rcx, [rbx+32]
    mov [rax+128], rcx
    mov [rbx+32], rax
.Lh3_ensure_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lh3_dup_range: rdi=ptr rsi=len -> rax cstr/0 *)
; {|.Lh3_dup_range:
    jmp .Lq_dupz|}
(* .Lh3_fmt_u64: rdi=buf rsi=val -> rax len, NUL-term *)
; {|.Lh3_fmt_u64:
    push rbx
    push r12
    sub rsp, 40
    mov rbx, rdi
    mov rax, rsi
    lea r12, [rsp+32]
    mov byte ptr [r12], 0
    mov ecx, 10
.Lh3_fmt_loop:
    xor edx, edx
    div rcx
    add dl, 48
    dec r12
    mov [r12], dl
    test rax, rax
    jnz .Lh3_fmt_loop
    lea rax, [rsp+32]
    sub rax, r12
    mov [rsp], rax
    mov rdi, rbx
    mov rsi, r12
    lea rdx, [rax+1]
    call memcpy@PLT
    mov rax, [rsp]
    add rsp, 40
    pop r12
    pop rbx
    ret|}
(* .Lh3_maybe_bind: rdi=ss *)
; {|.Lh3_maybe_bind:
    cmp qword ptr [rdi+24], 0
    jne .Lh3_mb_ret
    cmp qword ptr [rdi+8], 0
    je .Lh3_mb_ret
    mov rax, [rdi+8]
    cmp qword ptr [rax+352], 0
    je .Lh3_mb_ret
    cmp qword ptr [rdi], 0
    je .Lh3_mb_ret
    push rbx
    push r12
    push r13
    sub rsp, 32
    mov rbx, rdi
    mov qword ptr [rsp], -1
    mov qword ptr [rsp+8], -1
    mov qword ptr [rsp+16], -1
    mov rax, [rbx+8]
    mov rdi, [rax]
    lea rsi, [rsp]
    xor edx, edx|} ];
  sym 8;
  ins
    [ {|    test eax, eax
    jnz .Lh3_mb_out
    mov rax, [rbx+8]
    mov rdi, [rax]
    lea rsi, [rsp+8]
    xor edx, edx|} ];
  sym 8;
  ins
    [ {|    test eax, eax
    jnz .Lh3_mb_out
    mov rax, [rbx+8]
    mov rdi, [rax]
    lea rsi, [rsp+16]
    xor edx, edx|} ];
  sym 8;
  ins
    [ {|    test eax, eax
    jnz .Lh3_mb_out
    mov rdi, [rbx]
    mov rsi, [rsp]|} ];
  sym 47;
  ins
    [ {|    test eax, eax
    jnz .Lh3_mb_out
    mov rdi, [rbx]
    mov rsi, [rsp+8]
    mov rdx, [rsp+16]|} ];
  sym 48;
  ins
    [ {|    test eax, eax
    jnz .Lh3_mb_out
    mov qword ptr [rbx+24], 1
.Lh3_mb_out:
    add rsp, 32
    pop r13
    pop r12
    pop rbx
.Lh3_mb_ret:
    ret|} ]
;
  (* .Lh3_feed: rdi=ss rsi=sid rdx=data rcx=n r8=fin -> eax *)
  ins
    [ {|.Lh3_feed:
    cmp qword ptr [rdi], 0
    je .Lh3_feed_bad
    cmp qword ptr [rdi+8], 0
    je .Lh3_feed_bad
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov [rsp], r8
    mov rsi, r12
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_feed_fail
    mov r15, rax
    mov [rsp+8], r13
    mov [rsp+16], r14
    mov rax, [rsp]
    mov [rsp+24], rax
    cmp qword ptr [r15+104], 0
    je .Lh3_feed_read
    lea rdi, [r15+96]
    mov rsi, r13
    mov rdx, r14
    call .Lq_buf_append
    test eax, eax
    jz .Lh3_feed_fail
    cmp qword ptr [rsp], 0
    je .Lh3_feed_pend_in
    mov qword ptr [r15+120], 1
.Lh3_feed_pend_in:
    mov rax, [r15+96]
    mov [rsp+8], rax
    mov rax, [r15+104]
    mov [rsp+16], rax
    mov rax, [r15+120]
    mov [rsp+24], rax
.Lh3_feed_read:
    mov rdi, [rbx]
    mov rsi, r12
    mov rdx, [rsp+8]
    mov rcx, [rsp+16]
    xor r8d, r8d
    cmp qword ptr [rsp+24], 0
    je .Lh3_feed_fin_set
    mov r8d, 1
.Lh3_feed_fin_set:|} ];
  sym 53;
  ins
    [ {|    test rax, rax
    jns .Lh3_feed_used
    mov [rbx+64], rax
    xor eax, eax
    jmp .Lh3_feed_out
.Lh3_feed_used:
    mov [rsp+32], rax
    test rax, rax
    jz .Lh3_feed_rest
    mov rax, [rbx+8]
    mov rdi, [rax]
    mov rsi, r12
    mov rdx, [rsp+32]|} ];
  sym 4;
  ins
    [ "    mov rax, [rbx+8]";
      "    mov rdi, [rax]";
      "    mov rsi, [rsp+32]" ];
  sym 3;
  ins
    [ {|.Lh3_feed_rest:
    mov rax, [rsp+32]
    cmp rax, [rsp+16]
    jae .Lh3_feed_clear
    cmp qword ptr [r15+104], 0
    jne .Lh3_feed_shift
    lea rdi, [r15+96]
    mov rsi, [rsp+8]
    add rsi, [rsp+32]
    mov rdx, [rsp+16]
    sub rdx, [rsp+32]
    call .Lq_buf_append
    test eax, eax
    jz .Lh3_feed_fail
    mov rax, [rsp+24]
    mov [r15+120], rax
    jmp .Lh3_feed_ok
.Lh3_feed_shift:
    mov rdi, [r15+96]
    mov rsi, rdi
    add rsi, [rsp+32]
    mov rdx, [r15+104]
    sub rdx, [rsp+32]
    mov [rsp+40], rdx
    call memmove@PLT
    mov rax, [rsp+40]
    mov [r15+104], rax
    jmp .Lh3_feed_ok
.Lh3_feed_clear:
    mov qword ptr [r15+104], 0
    mov qword ptr [r15+120], 0
.Lh3_feed_ok:
    xor eax, eax
    jmp .Lh3_feed_out
.Lh3_feed_fail:
    mov rax, -1
.Lh3_feed_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_feed_bad:
    mov rax, -1
    ret|}
(* .Lh3_retry: rdi=ss *)
; {|.Lh3_retry:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, [rbx+32]
.Lh3_retry_loop:
    test r12, r12
    jz .Lh3_retry_out
    mov r13, [r12+128]
    cmp qword ptr [r12+104], 0
    je .Lh3_retry_next
    mov rdi, rbx
    mov rsi, [r12]
    xor edx, edx
    xor ecx, ecx
    xor r8d, r8d
    call .Lh3_feed
.Lh3_retry_next:
    mov r12, r13
    jmp .Lh3_retry_loop
.Lh3_retry_out:
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* .Lh3_write_step: rdi=ss rsi=path rdx=pi rcx=buf r8=buflen
     r9=&wd -> rax nw / -2000000002 blocked / negative *)
  ins
    [ {|.Lh3_write_step:
    cmp qword ptr [rdi], 0
    je .Lh3_ws_bad
    cmp qword ptr [rdi+8], 0
    je .Lh3_ws_bad
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 112
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov [rsp], r9
    mov qword ptr [rsp+8], 0
    call .Lh3_retry
.Lh3_ws_loop:
    cmp qword ptr [rsp+8], 64
    jae .Lh3_ws_blocked
    mov qword ptr [rsp+16], -1
    mov qword ptr [rsp+24], 0
    mov rdi, [rbx]
    lea rsi, [rsp+16]
    lea rdx, [rsp+24]
    lea rcx, [rsp+32]
    mov r8, 4|} ];
  sym 59;
  ins
    [ {|    test rax, rax
    jg .Lh3_ws_have
    test rax, rax
    jns .Lh3_ws_blocked
    mov [rbx+64], rax
    jmp .Lh3_ws_blocked
.Lh3_ws_have:
    mov [rsp+96], rax
    mov qword ptr [rsp+104], 1
    cmp qword ptr [rsp+24], 1
    jne .Lh3_ws_flags
    or qword ptr [rsp+104], 2
.Lh3_ws_flags:
    mov qword ptr [rsp+88], 0
    call .Lq_now_ns
    push rax
    push qword ptr [rsp+96+8]
    lea rax, [rsp+32+16]
    push rax
    push qword ptr [rsp+16+24]
    push qword ptr [rsp+104+32]
    lea rax, [rsp+88+40]
    push rax
    mov rax, [rbx+8]
    mov rdi, [rax]
    mov rsi, r12
    mov edx, 1
    mov rcx, r13
    mov r8, r14
    mov r9, r15|} ];
  sym 15;
  ins
    [ {|    add rsp, 48
    cmp rax, -240
    je .Lh3_ws_wb
    test rax, rax
    jns .Lh3_ws_nw
    jmp .Lh3_ws_out
.Lh3_ws_wb:
    cmp qword ptr [rsp+88], 0
    jle .Lh3_ws_next
    mov rdi, [rbx]
    mov rsi, [rsp+16]
    mov rdx, [rsp+88]|} ];
  sym 46;
  ins
    [ {|.Lh3_ws_next:
    inc qword ptr [rsp+8]
    jmp .Lh3_ws_loop
.Lh3_ws_nw:
    mov [rsp+80], rax
    cmp qword ptr [rsp+88], 0
    jle .Lh3_ws_nw_check
    mov rdi, [rbx]
    mov rsi, [rsp+16]
    mov rdx, [rsp+88]|} ];
  sym 46;
  ins
    [ {|.Lh3_ws_nw_check:
    cmp qword ptr [rsp+80], 0
    je .Lh3_ws_blocked
    mov rax, [rsp]
    mov rcx, [rsp+88]
    mov [rax], rcx
    mov rax, [rsp+80]
    jmp .Lh3_ws_out
.Lh3_ws_blocked:
    mov rax, -2000000002
.Lh3_ws_out:
    add rsp, 112
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_ws_bad:
    mov rax, -1
    ret|} ]
;
  (* .Lh3_destroy: rdi=ss *)
  ins
    [ {|.Lh3_destroy:
    push rbx
    push r12
    push r13
    sub rsp, 16
    mov rbx, rdi
    cmp qword ptr [rbx+8], 0
    je .Lh3_des_del
    mov rax, [rbx+8]
    cmp [rax+376], rbx
    jne .Lh3_des_del
    mov qword ptr [rax+376], 0
.Lh3_des_del:
    cmp qword ptr [rbx], 0
    je .Lh3_des_streams
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+416], 0
    je .Lh3_des_streams
    mov rdi, [rbx]|} ];
  sym 52;
  ins
    [ {|.Lh3_des_streams:
    mov r12, [rbx+32]
.Lh3_des_stream_loop:
    test r12, r12
    jz .Lh3_des_pending
    mov r13, [r12+128]
    mov rax, [r12+8]
    mov [rsp], rax
.Lh3_des_hdr_loop:
    mov rax, [rsp]
    test rax, rax
    jz .Lh3_des_hdr_done
    mov rcx, [rax+16]
    mov [rsp], rcx
    mov [rsp+8], rax
    mov rdi, [rax]
    call free@PLT
    mov rax, [rsp+8]
    mov rdi, [rax+8]
    call free@PLT
    mov rdi, [rsp+8]
    call free@PLT
    jmp .Lh3_des_hdr_loop
.Lh3_des_hdr_done:
    mov rdi, [r12+24]
    call free@PLT
    mov rdi, [r12+96]
    call free@PLT
    mov rdi, [r12+72]
    call free@PLT
    mov rdi, r12
    call free@PLT
    mov r12, r13
    jmp .Lh3_des_stream_loop
.Lh3_des_pending:
    mov rdi, [rbx+40]
    call free@PLT
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1712]
    mov rsi, [rbx+72]
    mov edx, 3145728
    call .Lq_reg_clear
    mov rdi, rbx
    call free@PLT
    add rsp, 16
    pop r13
    pop r12
    pop rbx
    ret|}
(* nghttp3 callbacks; ud is the session *)
; {|.Lh3_cb_acked:
    xor eax, eax
    ret|}
(* close(c,sid,code,ud,sud) *)
; {|.Lh3_cb_close:
    test rcx, rcx
    jz .Lh3_cb_close_ret
    push rbx
    mov rdi, rcx
    call .Lh3_get
    test rax, rax
    jz .Lh3_cb_close_out
    mov qword ptr [rax+64], 1
.Lh3_cb_close_out:
    pop rbx
.Lh3_cb_close_ret:
    xor eax, eax
    ret|}
(* data(c,sid,data,n,ud,sud) *)
; {|.Lh3_cb_data:
    test r8, r8
    jz .Lh3_cb_data_ret
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov rbx, r8
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_cb_data_fail
    lea rdi, [rax+24]
    mov rsi, r13
    mov rdx, r14
    call .Lq_buf_append
    test eax, eax
    jz .Lh3_cb_data_fail
    xor eax, eax
    jmp .Lh3_cb_data_out
.Lh3_cb_data_fail:
    mov rax, -1
.Lh3_cb_data_out:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_data_ret:
    xor eax, eax
    ret|}
(* begin(c,sid,ud,sud) *)
; {|.Lh3_cb_begin:
    test rdx, rdx
    jz .Lh3_cb_begin_ret
    push rbx
    push r12
    push r13
    mov rdi, rdx
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_cb_begin_fail
    xor eax, eax
    jmp .Lh3_cb_begin_out
.Lh3_cb_begin_fail:
    mov rax, -1
.Lh3_cb_begin_out:
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_begin_ret:
    xor eax, eax
    ret|} ];
  (* header(c,sid,token,name,value,flags,ud,sud):
     ud at [rsp+8] on entry *)
  ins
    [ {|.Lh3_cb_header:
    mov rax, [rsp+8]
    test rax, rax
    jz .Lh3_cb_hdr_ret0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov rbx, rax
    mov r12, rsi
    mov r13, rcx
    mov r14, r8
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_cb_hdr_fail
    mov r15, rax
    mov rdi, r13|} ];
  sym 60;
  ins
    [ "    mov [rsp], rax";
      "    mov [rsp+8], rdx";
      "    mov rdi, r14" ];
  sym 60;
  ins
    [ {|    mov [rsp+16], rax
    mov [rsp+24], rdx
    cmp qword ptr [rsp+8], 0
    je .Lh3_cb_hdr_nb_ok
    cmp qword ptr [rsp], 0
    je .Lh3_cb_hdr_fail
.Lh3_cb_hdr_nb_ok:
    cmp qword ptr [rsp+24], 0
    je .Lh3_cb_hdr_vb_ok
    cmp qword ptr [rsp+16], 0
    je .Lh3_cb_hdr_fail
.Lh3_cb_hdr_vb_ok:
    mov edi, 1
    mov esi, 24
    call calloc@PLT
    test rax, rax
    jz .Lh3_cb_hdr_fail
    mov [rsp+32], rax
    mov rdi, [rsp]
    mov rsi, [rsp+8]
    call .Lq_dupz
    mov rcx, [rsp+32]
    mov [rcx], rax
    mov rdi, [rsp+16]
    mov rsi, [rsp+24]
    call .Lq_dupz
    mov rcx, [rsp+32]
    mov [rcx+8], rax
    cmp qword ptr [rcx], 0
    je .Lh3_cb_hdr_oom
    cmp qword ptr [rcx+8], 0
    je .Lh3_cb_hdr_oom
    lea rax, [r15+8]
.Lh3_cb_hdr_tail:
    cmp qword ptr [rax], 0
    je .Lh3_cb_hdr_link
    mov rax, [rax]
    lea rax, [rax+16]
    jmp .Lh3_cb_hdr_tail
.Lh3_cb_hdr_link:
    mov rcx, [rsp+32]
    mov [rax], rcx
    mov rdi, [rcx]
    lea rsi, [rip + .Lh3_status_name]
    call strcmp@PLT
    test eax, eax
    jnz .Lh3_cb_hdr_ok
    mov rcx, [rsp+32]
    mov rdi, [rcx+8]
    xor esi, esi
    mov edx, 10
    call strtoul@PLT
    mov [r15+16], rax
.Lh3_cb_hdr_ok:
    xor eax, eax
    jmp .Lh3_cb_hdr_out
.Lh3_cb_hdr_oom:
    mov rax, [rsp+32]
    mov rdi, [rax]
    call free@PLT
    mov rax, [rsp+32]
    mov rdi, [rax+8]
    call free@PLT
    mov rdi, [rsp+32]
    call free@PLT
.Lh3_cb_hdr_fail:
    mov rax, -1
.Lh3_cb_hdr_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_hdr_ret0:
    xor eax, eax
    ret
.Lh3_status_name: .asciz ":status"|}
(* end_headers(c,sid,fin,ud,sud) *)
; {|.Lh3_cb_end_headers:
    test rcx, rcx
    jz .Lh3_cb_eh_ret
    push rbx
    push r12
    push r13
    mov rbx, rcx
    mov r12, rsi
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_cb_eh_fail
    cmp qword ptr [rbx+16], 0
    je .Lh3_cb_eh_ok
    mov rax, [rbx+48]
    cmp rax, [rbx+56]
    jb .Lh3_cb_eh_store
    mov r13, [rbx+56]
    test r13, r13
    jnz .Lh3_cb_eh_grow
    mov r13, 8
    jmp .Lh3_cb_eh_realloc
.Lh3_cb_eh_grow:
    shl r13, 1
.Lh3_cb_eh_realloc:
    mov rdi, [rbx+40]
    lea rsi, [r13*8]
    call realloc@PLT
    test rax, rax
    jz .Lh3_cb_eh_fail
    mov [rbx+40], rax
    mov [rbx+56], r13
.Lh3_cb_eh_store:
    mov rax, [rbx+40]
    mov rcx, [rbx+48]
    mov [rax+rcx*8], r12
    inc qword ptr [rbx+48]
.Lh3_cb_eh_ok:
    xor eax, eax
    jmp .Lh3_cb_eh_out
.Lh3_cb_eh_fail:
    mov rax, -1
.Lh3_cb_eh_out:
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_eh_ret:
    xor eax, eax
    ret|}
(* end_stream(c,sid,ud,sud) *)
; {|.Lh3_cb_end_stream:
    test rdx, rdx
    jz .Lh3_cb_es_ret
    push rbx
    mov rdi, rdx
    call .Lh3_get
    test rax, rax
    jz .Lh3_cb_es_out
    mov qword ptr [rax+56], 1
.Lh3_cb_es_out:
    pop rbx
.Lh3_cb_es_ret:
    xor eax, eax
    ret|}
(* stop(c,sid,code,ud,sud) *)
; {|.Lh3_cb_stop:
    test rcx, rcx
    jz .Lh3_cb_stop_ret
    cmp qword ptr [rcx+8], 0
    je .Lh3_cb_stop_fail
    push rbx
    push r12
    push r13
    mov rbx, rcx
    mov r12, rsi
    mov r13, rdx
    mov rax, [rbx+8]
    mov rdi, [rax]
    mov rsi, r12
    mov rdx, r13|} ];
  sym 13;
  ins
    [ {|    xor eax, eax
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_stop_fail:
    mov rax, -1
    ret
.Lh3_cb_stop_ret:
    xor eax, eax
    ret|}
(* reset(c,sid,code,ud,sud) *)
; {|.Lh3_cb_reset:
    test rcx, rcx
    jz .Lh3_cb_reset_ret
    cmp qword ptr [rcx+8], 0
    je .Lh3_cb_reset_fail
    push rbx
    push r12
    push r13
    mov rbx, rcx
    mov r12, rsi
    mov r13, rdx
    mov rax, [rbx+8]
    mov rdi, [rax]
    mov rsi, r12
    mov rdx, r13|} ];
  sym 12;
  ins
    [ {|    xor eax, eax
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_cb_reset_fail:
    mov rax, -1
    ret
.Lh3_cb_reset_ret:
    xor eax, eax
    ret|}
(* read_data(c,sid,vecs,veccnt,pflags,ud,sud): ud=r9 *)
; {|.Lh3_read_data:
    test r9, r9
    jz .Lh3_rd_fail
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, r9
    mov r12, rdx
    mov r13, r8
    mov [rsp], rcx
    mov rdi, rbx
    call .Lh3_get
    test rax, rax
    jnz .Lh3_rd_have
    mov dword ptr [r13], 1
    xor eax, eax
    jmp .Lh3_rd_out
.Lh3_rd_have:
    cmp qword ptr [rsp], 0
    je .Lh3_rd_zero
    mov rcx, [rax+80]
    sub rcx, [rax+88]
    test rcx, rcx
    jnz .Lh3_rd_vec
    mov dword ptr [r13], 1
.Lh3_rd_zero:
    xor eax, eax
    jmp .Lh3_rd_out
.Lh3_rd_vec:
    mov rdx, [rax+72]
    add rdx, [rax+88]
    mov [r12], rdx
    mov [r12+8], rcx
    add [rax+88], rcx
    mov eax, 1
.Lh3_rd_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_rd_fail:
    mov rax, -1
    ret|}
(* .Lh3_make_callbacks: rdi=cbs[14] *)
; {|.Lh3_make_callbacks:
    push rbx
    mov rbx, rdi
    xor esi, esi
    mov edx, 112
    call memset@PLT
    lea rax, [rip + .Lh3_cb_acked]
    mov [rbx], rax
    lea rax, [rip + .Lh3_cb_close]
    mov [rbx+8], rax
    lea rax, [rip + .Lh3_cb_data]
    mov [rbx+16], rax
    lea rax, [rip + .Lh3_cb_begin]
    mov [rbx+32], rax
    lea rax, [rip + .Lh3_cb_header]
    mov [rbx+40], rax
    lea rax, [rip + .Lh3_cb_end_headers]
    mov [rbx+48], rax
    lea rax, [rip + .Lh3_cb_stop]
    mov [rbx+80], rax
    lea rax, [rip + .Lh3_cb_end_stream]
    mov [rbx+88], rax
    lea rax, [rip + .Lh3_cb_reset]
    mov [rbx+96], rax
    pop rbx
    ret|} ]
;
  (* public surfaces; validation order mirrors interp dispatch
     then quic_stubs.c *)
  ins
    [ {|sa_std_http3_session_create:
    test rdi, rdi
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov qword ptr [rbx], 0
    call .Lqdyn_ensure
    test eax, eax
    jz .Lh3_create_unsup
    mov edi, 1
    mov esi, 96
    call calloc@PLT
    test rax, rax
    jz .Lh3_create_nomem
    mov r12, rax
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1712]
    mov rsi, r12
    mov edx, 3145728
    call .Lq_reg_add
    test rax, rax
    jz .Lh3_create_reg_fail
    mov [r12+72], rax
    mov [rbx], rax
    xor eax, eax
    jmp .Lh3_create_out
.Lh3_create_reg_fail:
    mov rdi, r12
    call free@PLT
.Lh3_create_nomem:
    mov rax, -12
    jmp .Lh3_create_out
.Lh3_create_unsup:
    mov rax, -1
.Lh3_create_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* session_bind(session,conn) *)
; {|sa_std_http3_session_bind:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 176
    mov r12, rsi
    call .Lh3_sess_of
    mov rbx, rax
    mov rdi, r12
    call .Lq_conn_of
    mov r13, rax
    test rbx, rbx
    jz .Lh3_bind_bad22
    test r13, r13
    jz .Lh3_bind_bad22
    call .Lqdyn_ensure
    test eax, eax
    jz .Lh3_bind_unsup
    cmp qword ptr [rbx], 0
    jne .Lh3_bind_bad22
    cmp qword ptr [r13+376], 0
    jne .Lh3_bind_bad22
    mov [rbx+8], r13
    mov rax, [r13+56]
    mov [rbx+16], rax
    lea rdi, [rsp]
    call .Lh3_make_callbacks
    lea rdi, [rsp+112]
    xor esi, esi
    mov edx, 48
    call memset@PLT
    mov qword ptr [rsp+120], 4096
    mov qword ptr [rsp+128], 4096
    mov qword ptr [rsp+136], 100
    mov qword ptr [rsp+160], 0
    push 0
    push rbx
    lea rdi, [rsp+160+16]
    mov esi, 1
    lea rdx, [rsp+16]
    mov ecx, 1
    lea r8, [rsp+112+16]
    xor r9d, r9d
    cmp qword ptr [rbx+16], 0
    je .Lh3_bind_client|} ];
  sym 55;
  ins [ "    jmp .Lh3_bind_rc"; ".Lh3_bind_client:" ];
  sym 50;
  ins
    [ {|.Lh3_bind_rc:
    add rsp, 16
    test eax, eax
    jnz .Lh3_bind_io
    mov rax, [rsp+160]
    mov [rbx], rax
    mov [r13+376], rbx
    mov rdi, rbx
    call .Lh3_maybe_bind
    xor eax, eax
    jmp .Lh3_bind_out
.Lh3_bind_io:
    mov qword ptr [rbx+8], 0
    mov rax, -5
    jmp .Lh3_bind_out
.Lh3_bind_unsup:
    mov rax, -1
    jmp .Lh3_bind_out
.Lh3_bind_bad22:
    mov rax, -22
.Lh3_bind_out:
    add rsp, 176
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_std_http3_session_destroy:
    test rdi, rdi
    jz .Lq_ok0
    push rbx
    push r12
    push r13
    call .Lh3_sess_of
    test rax, rax
    jz .Lh3_destroy_bad22
    mov rdi, rax
    call .Lh3_destroy
    xor eax, eax
    jmp .Lh3_destroy_out
.Lh3_destroy_bad22:
    mov rax, -22
.Lh3_destroy_out:
    pop r13
    pop r12
    pop rbx
    ret|} ]
;
  (* submit_request(session,method,mlen,auth,alen,path,plen,
     body,blen,out_sid); stack: body +8 blen +16 out +24 *)
  ins
    [ {|sa_std_http3_submit_request:
    mov rax, [rsp+32]
    test rax, rax
    jz .Lq_bad22
    mov qword ptr [rax], -1
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 384
    mov [rsp], rax
    mov [rsp+8], rsi
    mov [rsp+16], rdx
    mov [rsp+24], rcx
    mov [rsp+32], r8
    mov [rsp+40], r9
    mov rax, [rsp+384+40+8]
    mov [rsp+64], rax
    mov rax, [rsp+384+40+16]
    mov [rsp+48], rax
    mov rax, [rsp+384+40+24]
    mov [rsp+56], rax
    call .Lh3_sess_of
    mov rbx, rax
    test rbx, rbx
    jz .Lh3_req_bad22
    cmp qword ptr [rbx+16], 0
    jne .Lh3_req_bad22
    call .Lqdyn_ensure
    test eax, eax
    jz .Lh3_req_unsup
    cmp qword ptr [rbx+8], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+16], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+16], 16777216
    ja .Lh3_req_bad22
    cmp qword ptr [rsp+8], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+32], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+32], 16777216
    ja .Lh3_req_bad22
    cmp qword ptr [rsp+24], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+64], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+64], 16777216
    ja .Lh3_req_bad22
    cmp qword ptr [rsp+40], 0
    je .Lh3_req_bad22
    cmp qword ptr [rsp+56], 16777216
    ja .Lh3_req_bad22
    cmp qword ptr [rsp+56], 0
    je .Lh3_req_args_ok
    cmp qword ptr [rsp+48], 0
    je .Lh3_req_bad22
.Lh3_req_args_ok:
    mov rdi, [rsp+8]
    mov rsi, [rsp+16]
    call .Lq_dupz
    mov [rsp+72], rax
    mov rdi, [rsp+24]
    mov rsi, [rsp+32]
    call .Lq_dupz
    mov [rsp+80], rax
    mov rdi, [rsp+40]
    mov rsi, [rsp+64]
    call .Lq_dupz
    mov [rsp+88], rax
    mov rdi, [rsp+56]
    test rdi, rdi
    jnz .Lh3_req_body_alloc
    mov edi, 1
.Lh3_req_body_alloc:
    call malloc@PLT
    mov [rsp+96], rax
    cmp qword ptr [rsp+72], 0
    je .Lh3_req_nomem
    cmp qword ptr [rsp+80], 0
    je .Lh3_req_nomem
    cmp qword ptr [rsp+88], 0
    je .Lh3_req_nomem
    cmp qword ptr [rsp+96], 0
    je .Lh3_req_nomem
    cmp qword ptr [rsp+56], 0
    je .Lh3_req_bound
    mov rdi, [rsp+96]
    mov rsi, [rsp+48]
    mov rdx, [rsp+56]
    call memcpy@PLT
.Lh3_req_bound:
    cmp qword ptr [rbx+24], 0
    jne .Lh3_req_open
    mov rdi, rbx
    call .Lh3_maybe_bind
.Lh3_req_open:
    mov qword ptr [rsp+104], -1
    mov rax, [rbx+8]
    mov rdi, [rax]
    lea rsi, [rsp+104]
    xor edx, edx|} ];
  sym 7;
  ins
    [ {|    test eax, eax
    jnz .Lh3_req_io_free
    mov rdi, rbx
    mov rsi, [rsp+104]
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_req_nomem
    mov r12, rax
    mov rdi, [r12+72]
    call free@PLT
    mov rax, [rsp+96]
    mov [r12+72], rax
    mov qword ptr [rsp+96], 0
    mov rax, [rsp+56]
    mov [r12+80], rax
    mov qword ptr [r12+88], 0
    lea rdi, [rsp+112]
    mov rsi, [rsp+56]
    call .Lh3_fmt_u64
    mov [rsp+136], rax
    lea rdi, [rsp+144]
    xor esi, esi
    mov edx, 200
    call memset@PLT
    lea rax, [rip + .Lh3_nv_method]
    mov [rsp+144], rax
    mov rax, [rsp+72]
    mov [rsp+152], rax
    mov qword ptr [rsp+160], 7
    mov rax, [rsp+16]
    mov [rsp+168], rax
    lea rax, [rip + .Lh3_nv_scheme]
    mov [rsp+184], rax
    lea rax, [rip + .Lh3_nv_https]
    mov [rsp+192], rax
    mov qword ptr [rsp+200], 7
    mov qword ptr [rsp+208], 5
    lea rax, [rip + .Lh3_nv_authority]
    mov [rsp+224], rax
    mov rax, [rsp+80]
    mov [rsp+232], rax
    mov qword ptr [rsp+240], 10
    mov rax, [rsp+32]
    mov [rsp+248], rax
    lea rax, [rip + .Lh3_nv_path]
    mov [rsp+264], rax
    mov rax, [rsp+88]
    mov [rsp+272], rax
    mov qword ptr [rsp+280], 5
    mov rax, [rsp+64]
    mov [rsp+288], rax
    lea rax, [rip + .Lh3_nv_clen]
    mov [rsp+304], rax
    lea rax, [rsp+112]
    mov [rsp+312], rax
    mov qword ptr [rsp+320], 14
    mov rax, [rsp+136]
    mov [rsp+328], rax
    lea rax, [rip + .Lh3_read_data]
    mov [rsp+344], rax
    xor r8d, r8d
    cmp qword ptr [rsp+56], 0
    je .Lh3_req_submit
    lea r8, [rsp+344]
.Lh3_req_submit:
    mov rdi, [rbx]
    mov rsi, [rsp+104]
    lea rdx, [rsp+144]
    mov ecx, 5
    xor r9d, r9d|} ];
  sym 57;
  ins
    [ {|    mov r13d, eax
    mov rdi, [rsp+72]
    call free@PLT
    mov rdi, [rsp+80]
    call free@PLT
    mov rdi, [rsp+88]
    call free@PLT
    test r13d, r13d
    jnz .Lh3_req_io
    mov rax, [rsp]
    mov rcx, [rsp+104]
    mov [rax], rcx
    xor eax, eax
    jmp .Lh3_req_out
.Lh3_req_io_free:
    mov rdi, [rsp+72]
    call free@PLT
    mov rdi, [rsp+80]
    call free@PLT
    mov rdi, [rsp+88]
    call free@PLT
    mov rdi, [rsp+96]
    call free@PLT
.Lh3_req_io:
    mov rax, -5
    jmp .Lh3_req_out
.Lh3_req_nomem:
    mov rdi, [rsp+72]
    call free@PLT
    mov rdi, [rsp+80]
    call free@PLT
    mov rdi, [rsp+88]
    call free@PLT
    mov rdi, [rsp+96]
    call free@PLT
    mov rax, -12
    jmp .Lh3_req_out
.Lh3_req_unsup:
    mov rax, -1
    jmp .Lh3_req_out
.Lh3_req_bad22:
    mov rax, -22
.Lh3_req_out:
    add rsp, 384
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_nv_method: .asciz ":method"
.Lh3_nv_scheme: .asciz ":scheme"
.Lh3_nv_https: .asciz "https"
.Lh3_nv_authority: .asciz ":authority"
.Lh3_nv_path: .asciz ":path"
.Lh3_nv_clen: .asciz "content-length"|} ]
;
  ins
    [ (* server_next_request(session,out_sid) *)
{|sa_std_http3_server_next_request:
    test rsi, rsi
    jz .Lq_bad22
    mov qword ptr [rsi], -1
    push rbx
    push r12
    push r13
    mov r12, rsi
    call .Lh3_sess_of
    mov rbx, rax
    test rbx, rbx
    jz .Lh3_next_bad22
    cmp qword ptr [rbx+16], 0
    je .Lh3_next_bad22
    cmp qword ptr [rbx+48], 0
    je .Lh3_next_again
    mov rax, [rbx+40]
    mov rax, [rax]
    mov [r12], rax
    mov rdi, [rbx+40]
    lea rsi, [rdi+8]
    mov rdx, [rbx+48]
    dec rdx
    shl rdx, 3
    call memmove@PLT
    dec qword ptr [rbx+48]
    xor eax, eax
    jmp .Lh3_next_out
.Lh3_next_again:
    mov rax, -11
    jmp .Lh3_next_out
.Lh3_next_bad22:
    mov rax, -22
.Lh3_next_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* request_field(session,sid,name,name_len,out,cap,out_len)
         stack out_len at entry +8 *)
; {|sa_std_http3_request_field:
    mov rax, [rsp+8]
    test rax, rax
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov [rsp], rax
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov [rsp+8], r9
    cmp r14, 0
    jl .Lh3_field_bad22
    cmp r14, 1048576
    ja .Lh3_field_bad22
    test r14, r14
    jz .Lh3_field_name_ok
    test r13, r13
    jz .Lh3_field_bad22
.Lh3_field_name_ok:
    cmp qword ptr [rsp+8], 0
    jl .Lh3_field_bad22
    call .Lh3_sess_of
    mov rbx, rax
    test rbx, rbx
    jz .Lh3_field_bad22
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_get
    test rax, rax
    jz .Lh3_field_again
    mov rax, [rax+8]
    mov [rsp+16], rax
.Lh3_field_loop:
    mov rax, [rsp+16]
    test rax, rax
    jz .Lh3_field_again
    mov rdi, [rax]
    call strlen@PLT
    cmp rax, r14
    jne .Lh3_field_next
    mov rax, [rsp+16]
    mov rdi, [rax]
    mov rsi, r13
    mov rdx, r14
    call memcmp@PLT
    test eax, eax
    jz .Lh3_field_found
.Lh3_field_next:
    mov rax, [rsp+16]
    mov rax, [rax+16]
    mov [rsp+16], rax
    jmp .Lh3_field_loop
.Lh3_field_found:
    mov rax, [rsp+16]
    mov rax, [rax+8]
    mov [rsp+24], rax
    mov rdi, rax
    call strlen@PLT
    mov [rsp+32], rax
    mov rcx, [rsp]
    mov [rcx], rax
    cmp qword ptr [rsp+8], 0
    je .Lh3_field_ok0
    mov rax, [rsp+32]
    cmp rax, [rsp+8]
    jbe .Lh3_field_n_set
    mov rax, [rsp+8]
.Lh3_field_n_set:
    mov [rsp+40], rax
    test rax, rax
    jz .Lh3_field_code
    test r15, r15
    jz .Lh3_field_bad22
    mov rdi, r15
    mov rsi, [rsp+24]
    mov rdx, [rsp+40]
    call memcpy@PLT
.Lh3_field_code:
    mov rax, [rsp+40]
    cmp rax, [rsp+32]
    jne .Lh3_field_trunc
.Lh3_field_ok0:
    xor eax, eax
    jmp .Lh3_field_out
.Lh3_field_trunc:
    mov eax, 9
    jmp .Lh3_field_out
.Lh3_field_again:
    mov rax, -11
    jmp .Lh3_field_out
.Lh3_field_bad22:
    mov rax, -22
.Lh3_field_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* submit_response(session,sid,status,body,blen) *)
  ins
    [ {|sa_std_http3_submit_response:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 176
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    cmp r15, 0
    jl .Lh3_resp_bad22
    cmp r15, 16777216
    ja .Lh3_resp_bad22
    test r15, r15
    jz .Lh3_resp_args_ok
    test r14, r14
    jz .Lh3_resp_bad22
.Lh3_resp_args_ok:
    call .Lh3_sess_of
    mov rbx, rax
    test rbx, rbx
    jz .Lh3_resp_bad22
    cmp qword ptr [rbx+16], 0
    je .Lh3_resp_bad22
    call .Lqdyn_ensure
    test eax, eax
    jz .Lh3_resp_unsup
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_ensure
    test rax, rax
    jz .Lh3_resp_nomem
    mov [rsp], rax
    mov rdi, r15
    test rdi, rdi
    jnz .Lh3_resp_alloc
    mov edi, 1
.Lh3_resp_alloc:
    call malloc@PLT
    test rax, rax
    jz .Lh3_resp_nomem
    mov [rsp+8], rax
    test r15, r15
    jz .Lh3_resp_store
    mov rdi, rax
    mov rsi, r14
    mov rdx, r15
    call memcpy@PLT
.Lh3_resp_store:
    mov rax, [rsp]
    mov rdi, [rax+72]
    call free@PLT
    mov rax, [rsp]
    mov rcx, [rsp+8]
    mov [rax+72], rcx
    mov [rax+80], r15
    mov qword ptr [rax+88], 0
    lea rdi, [rsp+16]
    mov esi, r13d
    call .Lh3_fmt_u64
    mov [rsp+40], rax
    lea rdi, [rsp+48]
    mov rsi, r15
    call .Lh3_fmt_u64
    mov [rsp+72], rax
    lea rdi, [rsp+80]
    xor esi, esi
    mov edx, 80
    call memset@PLT
    lea rax, [rip + .Lh3_nv_status]
    mov [rsp+80], rax
    lea rax, [rsp+16]
    mov [rsp+88], rax
    mov qword ptr [rsp+96], 7
    mov rax, [rsp+40]
    mov [rsp+104], rax
    lea rax, [rip + .Lh3_nv_clen]
    mov [rsp+120], rax
    lea rax, [rsp+48]
    mov [rsp+128], rax
    mov qword ptr [rsp+136], 14
    mov rax, [rsp+72]
    mov [rsp+144], rax
    lea rax, [rip + .Lh3_read_data]
    mov [rsp+160], rax
    mov rdi, [rbx]
    mov rsi, r12
    lea rdx, [rsp+80]
    mov ecx, 2
    lea r8, [rsp+160]|} ];
  sym 58;
  ins
    [ {|    test eax, eax
    jnz .Lh3_resp_io
    xor eax, eax
    jmp .Lh3_resp_out
.Lh3_resp_io:
    mov rax, -5
    jmp .Lh3_resp_out
.Lh3_resp_nomem:
    mov rax, -12
    jmp .Lh3_resp_out
.Lh3_resp_unsup:
    mov rax, -1
    jmp .Lh3_resp_out
.Lh3_resp_bad22:
    mov rax, -22
.Lh3_resp_out:
    add rsp, 176
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lh3_nv_status: .asciz ":status"|}
(* response_status(session,sid,out_status) *)
; {|sa_std_http3_response_status:
    test rdx, rdx
    jz .Lq_bad22
    mov dword ptr [rdx], 0
    push rbx
    push r12
    push r13
    mov r12, rsi
    mov r13, rdx
    call .Lh3_sess_of
    mov rbx, rax
    test rbx, rbx
    jz .Lh3_status_bad22
    mov rdi, rbx
    mov rsi, r12
    call .Lh3_get
    test rax, rax
    jz .Lh3_status_again
    cmp qword ptr [rax+16], 0
    je .Lh3_status_again
    mov ecx, [rax+16]
    mov [r13], ecx
    xor eax, eax
    jmp .Lh3_status_out
.Lh3_status_again:
    mov rax, -11
    jmp .Lh3_status_out
.Lh3_status_bad22:
    mov rax, -22
.Lh3_status_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* stream_read(session,sid,out,cap,out_read,out_fin) *)
; {|sa_std_http3_stream_read:
    test r8, r8
    jz .Lq_bad22
    mov qword ptr [r8], 0
    test r9, r9
    jz .Lh3_read_fin_ptr_ok
    mov dword ptr [r9], 0
.Lh3_read_fin_ptr_ok:
    cmp rcx, 0
    jl .Lq_bad22
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 32
    mov rbx, r8
    mov [rsp], r9
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    call .Lh3_sess_of
    test rax, rax
    jz .Lh3_read_bad22
    mov rdi, rax
    mov rsi, r12
    call .Lh3_get
    test rax, rax
    jz .Lh3_read_again
    mov r15, rax
    mov rax, [r15+32]
    sub rax, [r15+48]
    cmp rax, r14
    jbe .Lh3_read_n_set
    mov rax, r14
.Lh3_read_n_set:
    mov [rsp+8], rax
    mov qword ptr [rsp+16], 0
    cmp qword ptr [r15+56], 0
    je .Lh3_read_code
    mov rcx, [r15+48]
    add rcx, rax
    cmp rcx, [r15+32]
    jb .Lh3_read_code
    mov qword ptr [rsp+16], 1
.Lh3_read_code:
    mov qword ptr [rsp+24], 0
    cmp qword ptr [rsp+8], 0
    jne .Lh3_read_copy
    cmp qword ptr [r15+56], 0
    jne .Lh3_read_copy
    mov qword ptr [rsp+24], -11
.Lh3_read_copy:
    cmp qword ptr [rsp+8], 0
    je .Lh3_read_consume
    test r13, r13
    jz .Lh3_read_bad22
    mov rdi, r13
    mov rsi, [r15+24]
    add rsi, [r15+48]
    mov rdx, [rsp+8]
    call memcpy@PLT
.Lh3_read_consume:
    mov rax, [rsp+8]
    add [r15+48], rax
    mov rax, [rsp+8]
    mov [rbx], rax
    cmp qword ptr [rsp], 0
    je .Lh3_read_ret
    mov rax, [rsp]
    mov ecx, [rsp+16]
    mov [rax], ecx
.Lh3_read_ret:
    mov rax, [rsp+24]
    jmp .Lh3_read_out
.Lh3_read_again:
    mov rax, -11
    jmp .Lh3_read_out
.Lh3_read_bad22:
    mov rax, -22
.Lh3_read_out:
    add rsp, 32
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ]
