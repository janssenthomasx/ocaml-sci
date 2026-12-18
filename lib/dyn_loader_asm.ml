(* U2 loader core + U3 keyring for --link=dynamic ASM output.
   Emitted only in dynamic mode; static output keeps the honest
   probe surface byte-for-byte.  All libc/libsecret calls go
   through the PLT with SysV stack alignment (rsp % 16 = 0 at
   each call).  Semantics mirror the interpreter keyring path
   (lib/keyring_stubs.c, sci sa_crypto_keyring.zig): SA_KEYRING_LIB
   override, default libsecret-1.so.0, five symbols all-or-nothing
   with libglib fallback for g_error_free/g_free, status codes
   0/1/3/5/6/8/9 in sci order.  Missing library yields
   available=0 / ERR_UNSUPPORTED 8, never an ld.so failure. *)

let emit_dl_streq e =
  List.iter e
    [ {|.Lsa_dl_streq:
    xor ecx, ecx
.Lsa_dl_streq_loop:
    mov al, [rdi+rcx]
    cmp al, [rsi+rcx]
    jne .Lsa_dl_streq_no
    test al, al
    jz .Lsa_dl_streq_yes
    inc rcx
    jmp .Lsa_dl_streq_loop
.Lsa_dl_streq_yes:
    mov eax, 1
    ret
.Lsa_dl_streq_no:
    xor eax, eax
    ret|} ]

let emit_keyring_dynamic e =
  let lines =
    [ {|# ---- U2 loader core + U3 keyring (dynamic dlopen) ----|}
(* .Lkr_dup: rdi=ptr rsi=len -> rax=malloc cstr or 0 (cap 1MiB) *)
; {|.Lkr_dup:
    cmp rsi, 1048576
    ja .Lkr_dup_fail
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    lea rdi, [rsi+1]
    call malloc@PLT
    test rax, rax
    jz .Lkr_dup_out
    mov r13, rax
    mov rdi, rax
    mov rsi, rbx
    mov rcx, r12
    cld
    rep movsb
    mov byte ptr [r13+r12], 0
    mov rax, r13
.Lkr_dup_out:
    pop r13
    pop r12
    pop rbx
    ret
.Lkr_dup_fail:
    xor eax, eax
    ret|}
(* .Lkr_ensure -> eax ready 0/1.  State at sa_kr_state:
         +0 handle +8 loaded_path +16 ready +24 store +32 lookup
         +40 clear +48 error_free +56 g_free *)
; {|.Lkr_ensure:
    push rbx
    push r12
    push r13
    lea rdi, [rip + .Lkr_env_name]
    call getenv@PLT
    test rax, rax
    jz .Lkr_ensure_default
    cmp byte ptr [rax], 0
    jne .Lkr_ensure_have_path
.Lkr_ensure_default:
    lea rax, [rip + .Lkr_lib_name]
.Lkr_ensure_have_path:
    mov rbx, rax
    lea r12, [rip + sa_kr_state]
    mov rdi, [r12+8]
    test rdi, rdi
    jz .Lkr_ensure_load
    mov rsi, rbx
    call .Lsa_dl_streq
    test eax, eax
    jz .Lkr_ensure_load
    mov rax, [r12+16]
    jmp .Lkr_ensure_out
.Lkr_ensure_load:
    mov rdi, [r12]
    test rdi, rdi
    jz .Lkr_ensure_cleared
    call dlclose@PLT
.Lkr_ensure_cleared:
    xor eax, eax
    mov [r12], rax
    mov [r12+16], rax
    mov [r12+24], rax
    mov [r12+32], rax
    mov [r12+40], rax
    mov [r12+48], rax
    mov [r12+56], rax
    mov [r12+8], rbx
    mov rdi, rbx
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jz .Lkr_ensure_fail
    mov r13, rax
    mov rdi, rax
    lea rsi, [rip + .Lkr_sym_store]
    call dlsym@PLT
    mov [r12+24], rax
    mov rdi, r13
    lea rsi, [rip + .Lkr_sym_lookup]
    call dlsym@PLT
    mov [r12+32], rax
    mov rdi, r13
    lea rsi, [rip + .Lkr_sym_clear]
    call dlsym@PLT
    mov [r12+40], rax
    mov rdi, r13
    lea rsi, [rip + .Lkr_sym_errfree]
    call dlsym@PLT
    mov [r12+48], rax
    mov rdi, r13
    lea rsi, [rip + .Lkr_sym_gfree]
    call dlsym@PLT
    mov [r12+56], rax
    cmp qword ptr [r12+48], 0
    je .Lkr_ensure_glib
    cmp qword ptr [r12+56], 0
    jne .Lkr_ensure_check
.Lkr_ensure_glib:
    lea rdi, [rip + .Lkr_glib_name]
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jz .Lkr_ensure_check
    mov rbx, rax
    cmp qword ptr [r12+48], 0
    jne .Lkr_ensure_glib_gfree
    mov rdi, rbx
    lea rsi, [rip + .Lkr_sym_errfree]
    call dlsym@PLT
    mov [r12+48], rax
.Lkr_ensure_glib_gfree:
    cmp qword ptr [r12+56], 0
    jne .Lkr_ensure_check
    mov rdi, rbx
    lea rsi, [rip + .Lkr_sym_gfree]
    call dlsym@PLT
    mov [r12+56], rax
.Lkr_ensure_check:
    cmp qword ptr [r12+24], 0
    je .Lkr_ensure_bad
    cmp qword ptr [r12+32], 0
    je .Lkr_ensure_bad
    cmp qword ptr [r12+40], 0
    je .Lkr_ensure_bad
    cmp qword ptr [r12+48], 0
    je .Lkr_ensure_bad
    cmp qword ptr [r12+56], 0
    je .Lkr_ensure_bad
    mov [r12], r13
    mov qword ptr [r12+16], 1
    mov eax, 1
    jmp .Lkr_ensure_out
.Lkr_ensure_bad:
    mov rdi, r13
    call dlclose@PLT
.Lkr_ensure_fail:
    xor eax, eax
.Lkr_ensure_out:
    pop r13
    pop r12
    pop rbx
    ret
sa_keyring_available:
    sub rsp, 8
    call .Lkr_ensure
    add rsp, 8
    ret|}
(* set: rdi col rsi col_len rdx key rcx key_len r8 secret r9 secret_len
         frame: push rbx,r12-r15 (5) + sub 56 -> rsp%16=0 at calls;
         locals [rsp]=err [rsp+8]=coldup [rsp+16]=keydup
         [rsp+24]=secdup [rsp+32..] stack args area reused *)
; {|sa_keyring_set:
    test rdx, rdx
    jz .Lkr_set_invalid
    test r8, r8
    jz .Lkr_set_invalid
    test rcx, rcx
    jz .Lkr_set_invalid
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 80
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov [rsp+64], r9
    call .Lkr_ensure
    test eax, eax
    jz .Lkr_set_unsupported
    test r12, r12
    jz .Lkr_set_col_default
    test rbx, rbx
    jz .Lkr_set_nomem
    mov rdi, rbx
    mov rsi, r12
    call .Lkr_dup
    test rax, rax
    jz .Lkr_set_nomem
    mov [rsp+40], rax
    jmp .Lkr_set_key
.Lkr_set_col_default:
    lea rax, [rip + .Lkr_default_col]
    mov [rsp+40], rax
.Lkr_set_key:
    mov rdi, r13
    mov rsi, r14
    call .Lkr_dup
    test rax, rax
    jz .Lkr_set_nomem_free_col
    mov [rsp+48], rax
    mov rdi, r15
    mov rsi, [rsp+64]
    call .Lkr_dup
    test rax, rax
    jz .Lkr_set_nomem_free_key
    mov [rsp+56], rax
    mov qword ptr [rsp+32], 0
    lea rax, [rip + .Lkr_attr_key]
    mov [rsp], rax
    mov rax, [rsp+48]
    mov [rsp+8], rax
    mov qword ptr [rsp+16], 0
    lea rdi, [rip + .Lkr_schema]
    mov rsi, [rsp+40]
    mov rdx, [rsp+48]
    mov rcx, [rsp+56]
    xor r8d, r8d
    lea r9, [rsp+32]
    xor eax, eax
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+24]
    mov ebx, eax
    mov rdi, [rsp+32]
    test rdi, rdi
    jz .Lkr_set_noerr
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+48]
    mov ebx, -1
.Lkr_set_noerr:
    mov rdi, [rsp+56]
    call free@PLT
    mov rdi, [rsp+48]
    call free@PLT
    lea rax, [rip + .Lkr_default_col]
    cmp [rsp+40], rax
    je .Lkr_set_done
    mov rdi, [rsp+40]
    call free@PLT
.Lkr_set_done:
    test ebx, ebx
    jz .Lkr_set_io
    cmp ebx, -1
    je .Lkr_set_io
    xor eax, eax
    jmp .Lkr_set_out
.Lkr_set_io:
    mov eax, 6
    jmp .Lkr_set_out
.Lkr_set_unsupported:
    mov eax, 8
    jmp .Lkr_set_out
.Lkr_set_nomem_free_key:
    mov rdi, [rsp+48]
    call free@PLT
.Lkr_set_nomem_free_col:
    lea rax, [rip + .Lkr_default_col]
    cmp [rsp+40], rax
    je .Lkr_set_nomem
    mov rdi, [rsp+40]
    call free@PLT
.Lkr_set_nomem:
    mov eax, 5
.Lkr_set_out:
    add rsp, 80
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lkr_set_invalid:
    mov eax, 1
    ret|}
(* get: rdi key rsi key_len rdx out rcx cap r8 out_len *)
; {|sa_keyring_get:
    test r8, r8
    jz .Lkr_get_invalid
    mov qword ptr [r8], 0
    test rdi, rdi
    jz .Lkr_get_invalid
    test rsi, rsi
    jz .Lkr_get_invalid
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
    mov r15, r8
    call .Lkr_ensure
    test eax, eax
    jz .Lkr_get_unsupported
    mov rdi, rbx
    mov rsi, r12
    call .Lkr_dup
    test rax, rax
    jz .Lkr_get_nomem
    mov [rsp+8], rax
    mov qword ptr [rsp], 0
    lea rdi, [rip + .Lkr_schema]
    xor esi, esi
    lea rdx, [rsp]
    lea rcx, [rip + .Lkr_attr_key]
    mov r8, rax
    xor r9d, r9d
    xor eax, eax
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+32]
    mov rbx, rax
    mov rdi, [rsp+8]
    call free@PLT
    mov rdi, [rsp]
    test rdi, rdi
    jz .Lkr_get_noerr
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+48]
    test rbx, rbx
    jz .Lkr_get_io
    mov rdi, rbx
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+56]
    jmp .Lkr_get_io
.Lkr_get_noerr:
    test rbx, rbx
    jz .Lkr_get_notfound
    xor ecx, ecx
.Lkr_get_len:
    cmp byte ptr [rbx+rcx], 0
    je .Lkr_get_len_done
    inc rcx
    jmp .Lkr_get_len
.Lkr_get_len_done:
    mov [r15], rcx
    cmp rcx, r14
    ja .Lkr_get_trunc
    test r13, r13
    jz .Lkr_get_badout
    mov rdi, r13
    mov rsi, rbx
    cld
    rep movsb
    mov rdi, rbx
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+56]
    xor eax, eax
    jmp .Lkr_get_out
.Lkr_get_trunc:
    mov rdi, rbx
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+56]
    mov eax, 9
    jmp .Lkr_get_out
.Lkr_get_badout:
    mov rdi, rbx
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+56]
    mov eax, 1
    jmp .Lkr_get_out
.Lkr_get_notfound:
    mov eax, 3
    jmp .Lkr_get_out
.Lkr_get_io:
    mov eax, 6
    jmp .Lkr_get_out
.Lkr_get_nomem:
    mov eax, 5
    jmp .Lkr_get_out
.Lkr_get_unsupported:
    mov eax, 8
.Lkr_get_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lkr_get_invalid:
    mov eax, 1
    ret|}
(* remove: rdi key rsi key_len *)
; {|sa_keyring_remove:
    test rdi, rdi
    jz .Lkr_rm_invalid
    test rsi, rsi
    jz .Lkr_rm_invalid
    push rbx
    push r12
    push r13
    sub rsp, 16
    mov rbx, rdi
    mov r12, rsi
    call .Lkr_ensure
    test eax, eax
    jz .Lkr_rm_unsupported
    mov rdi, rbx
    mov rsi, r12
    call .Lkr_dup
    test rax, rax
    jz .Lkr_rm_nomem
    mov r13, rax
    mov qword ptr [rsp], 0
    lea rdi, [rip + .Lkr_schema]
    xor esi, esi
    lea rdx, [rsp]
    lea rcx, [rip + .Lkr_attr_key]
    mov r8, rax
    xor r9d, r9d
    xor eax, eax
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+40]
    mov ebx, eax
    mov rdi, r13
    call free@PLT
    mov rdi, [rsp]
    test rdi, rdi
    jz .Lkr_rm_noerr
    lea rax, [rip + sa_kr_state]
    call qword ptr [rax+48]
    mov ebx, -1
.Lkr_rm_noerr:
    cmp ebx, -1
    je .Lkr_rm_io
    test ebx, ebx
    jz .Lkr_rm_notfound
    xor eax, eax
    jmp .Lkr_rm_out
.Lkr_rm_notfound:
    mov eax, 3
    jmp .Lkr_rm_out
.Lkr_rm_io:
    mov eax, 6
    jmp .Lkr_rm_out
.Lkr_rm_nomem:
    mov eax, 5
    jmp .Lkr_rm_out
.Lkr_rm_unsupported:
    mov eax, 8
.Lkr_rm_out:
    add rsp, 16
    pop r13
    pop r12
    pop rbx
    ret
.Lkr_rm_invalid:
    mov eax, 1
    ret
.Lkr_env_name: .asciz "SA_KEYRING_LIB"
.Lkr_lib_name: .asciz "libsecret-1.so.0"
.Lkr_glib_name: .asciz "libglib-2.0.so.0"
.Lkr_sym_store: .asciz "secret_password_store_sync"
.Lkr_sym_lookup: .asciz "secret_password_lookup_sync"
.Lkr_sym_clear: .asciz "secret_password_clear_sync"
.Lkr_sym_errfree: .asciz "g_error_free"
.Lkr_sym_gfree: .asciz "g_free"
.Lkr_attr_key: .asciz "key"
.Lkr_default_col: .asciz "default"
.Lkr_schema_name: .asciz "org.sa.std.Keyring"
    .section .data.rel.ro
    .p2align 3
.Lkr_schema:
    .quad .Lkr_schema_name
    .long 2, 0
    .quad .Lkr_attr_key
    .long 0, 0
    .skip 496
    .long 0, 0
    .skip 56
    .text|} ]
  in
  List.iter e lines

(* U5 QUIC loader + U6a raw QUIC machine for --link=dynamic ASM
   output.  Mirrors the interpreter loader/machine in
   lib/quic_stubs.c (QI0/QI1): four libraries are dlopened
   independently, all 61 symbols are all-or-nothing per library,
   SA_QUIC_LIB_DIR when set and non-empty is authoritative, and
   the first missing library/symbol is named in the caps reason
   with its apt package.  U6a adds the raw client/server/stream
   machine (registry, endpoint, listener demux, caller-pumped
   polls); HTTP/3 (QI2) is still pending, so supported stays 0
   and protocolMachine stays false even when every library loads
   and raw QUIC works; caps booleans are real.
   State (sa_quic_state, .bss): +0 handles[4] +32 probed[4]
   +64 ready_all +72 env_copy +80 reason_len, reason at +128
   (512B), caps text at +640 (1024B), registries at +1664
   (eps arr/len/cap, conns arr/len/cap).  Symbol pointers land
   in sa_quic_syms[61]; indices follow quic_libs order below. *)

let quic_libs =
  [ ("libngtcp2.so.9", "libngtcp2-9",
     [ "ngtcp2_accept"; "ngtcp2_conn_client_new_versioned"; "ngtcp2_conn_del";
       "ngtcp2_conn_extend_max_offset"; "ngtcp2_conn_extend_max_stream_offset";
       "ngtcp2_conn_get_expiry"; "ngtcp2_conn_handle_expiry";
       "ngtcp2_conn_open_bidi_stream"; "ngtcp2_conn_open_uni_stream";
       "ngtcp2_conn_read_pkt_versioned"; "ngtcp2_conn_server_new_versioned";
       "ngtcp2_conn_set_tls_native_handle"; "ngtcp2_conn_shutdown_stream";
       "ngtcp2_conn_shutdown_stream_read";
       "ngtcp2_conn_write_connection_close_versioned";
       "ngtcp2_conn_writev_stream_versioned";
       "ngtcp2_settings_default_versioned";
       "ngtcp2_transport_params_default_versioned" ]);
    ("libngtcp2_crypto_gnutls.so.2", "libngtcp2-crypto-gnutls2",
     [ "ngtcp2_crypto_client_initial_cb"; "ngtcp2_crypto_decrypt_cb";
       "ngtcp2_crypto_delete_crypto_aead_ctx_cb";
       "ngtcp2_crypto_delete_crypto_cipher_ctx_cb"; "ngtcp2_crypto_encrypt_cb";
       "ngtcp2_crypto_get_path_challenge_data_cb";
       "ngtcp2_crypto_gnutls_configure_client_session";
       "ngtcp2_crypto_gnutls_configure_server_session";
       "ngtcp2_crypto_hp_mask_cb"; "ngtcp2_crypto_recv_client_initial_cb";
       "ngtcp2_crypto_recv_crypto_data_cb"; "ngtcp2_crypto_recv_retry_cb";
       "ngtcp2_crypto_update_key_cb"; "ngtcp2_crypto_version_negotiation_cb" ]);
    ("libgnutls.so.30", "libgnutls30t64",
     [ "gnutls_alpn_set_protocols"; "gnutls_certificate_allocate_credentials";
       "gnutls_certificate_free_credentials";
       "gnutls_certificate_set_x509_key_file";
       "gnutls_certificate_set_x509_system_trust";
       "gnutls_certificate_set_x509_trust_file"; "gnutls_credentials_set";
       "gnutls_deinit"; "gnutls_init"; "gnutls_priority_set_direct";
       "gnutls_server_name_set"; "gnutls_session_set_ptr";
       "gnutls_session_set_verify_cert" ]);
    ("libnghttp3.so.3", "libnghttp3-3",
     [ "nghttp3_conn_add_ack_offset"; "nghttp3_conn_add_write_offset";
       "nghttp3_conn_bind_control_stream"; "nghttp3_conn_bind_qpack_streams";
       "nghttp3_conn_block_stream"; "nghttp3_conn_client_new_versioned";
       "nghttp3_conn_close_stream"; "nghttp3_conn_del";
       "nghttp3_conn_read_stream"; "nghttp3_conn_resume_stream";
       "nghttp3_conn_server_new_versioned"; "nghttp3_conn_set_stream_user_data";
       "nghttp3_conn_submit_request"; "nghttp3_conn_submit_response";
       "nghttp3_conn_writev_stream"; "nghttp3_rcbuf_get_buf" ]) ]

(* U6a raw QUIC machine: transliteration of the QI1 half of
   lib/quic_stubs.c.  Struct layouts (own, malloc'd):
   endpoint 32: +0 listener
   listener 208: +0 fd +8 cred +16 local[128] +144 local_len
     +152 conns arr/len/cap +176 pending arr/len/cap
   conn 400: +0 ngconn +8 session +16 cred +24 ref.get_conn
     +32 ref.user +40 fd +48 owns_fd +56 is_server
     +64 local[128] +192 peer[128] +320 local_len +328 peer_len
     +336 scid[8] +344 sni_z +352 handshake_done +360 closed
     +368 streams +376 h3(reserved) +384 listener +392 handle
   raw_stream 128: +0 id +8 recv ptr/len/cap +32 recv_off
     +40 recv_fin +48 closed +56 send ptr/len/cap +80 send_off
     +88 send_fin +96 send_done +104 fin_pending +112 next
   Handles mirror interp: endpoint 0x100000+seq, conn
   0x200000+seq, seq from 1 and never reused (registry slots
   are cleared, not recycled), bogus handles report -22.
   Symbol indices into sa_quic_syms: ngtcp2 0 accept
   1 client_new 2 conn_del 3 extend_max_offset
   4 extend_max_stream_offset 5 get_expiry 6 handle_expiry
   7 open_bidi 8 open_uni 9 read_pkt 10 server_new
   11 set_tls_handle 12 shutdown_stream 13 shutdown_read
   14 write_close 15 writev_stream 16 settings_default
   17 tp_default; crypto 18 client_initial 19 decrypt
   20 del_aead 21 del_cipher 22 encrypt 23 path_chal
   24 conf_client 25 conf_server 26 hp_mask
   27 recv_client_initial 28 recv_crypto 29 recv_retry
   30 update_key 31 version_neg; gnutls 32 alpn
   33 cred_alloc 34 cred_free 35 key_file 36 system_trust
   37 trust_file 38 cred_set 39 deinit 40 init 41 priority
   42 sni 43 session_set_ptr 44 verify; nghttp3 45..60
   unused until the HTTP/3 slice. *)

let emit_quic_machine e =
  let ins = List.iter e in
  let sym idx =
    e "    lea rax, [rip + sa_quic_syms]";
    e (Printf.sprintf "    call qword ptr [rax+%d]" (idx * 8))
  in
  ins
    [ {|# ---- U6a raw quic machine (dynamic dlopen) ----|}
(* .Lq_now_ns -> rax; frame keeps rsp%16=0 at call *)
; {|.Lq_now_ns:
    sub rsp, 24
    mov edi, 1
    lea rsi, [rsp]
    call clock_gettime@PLT
    mov rax, [rsp]
    imul rax, rax, 1000000000
    add rax, [rsp+8]
    add rsp, 24
    ret|}
(* .Lq_random: rdi=ptr rsi=len, getrandom loop *)
; {|.Lq_random:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
.Lq_random_loop:
    test r12, r12
    jz .Lq_random_done
    mov rdi, rbx
    mov rsi, r12
    xor edx, edx
    call getrandom@PLT
    test rax, rax
    jle .Lq_random_done
    add rbx, rax
    sub r12, rax
    jmp .Lq_random_loop
.Lq_random_done:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_dupz: rdi=ptr rsi=len -> rax malloc cstr or 0.
         ptr may be null only when len=0. *)
; {|.Lq_dupz:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    lea rdi, [rsi+1]
    call malloc@PLT
    test rax, rax
    jz .Lq_dupz_out
    mov r13, rax
    test r12, r12
    jz .Lq_dupz_nul
    mov rdi, rax
    mov rsi, rbx
    mov rdx, r12
    call memcpy@PLT
.Lq_dupz_nul:
    mov byte ptr [r13+r12], 0
    mov rax, r13
.Lq_dupz_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_buf_append: rdi=&buf(ptr,len,cap) rsi=data rdx=n
         -> eax 1 ok / 0 nomem *)
; {|.Lq_buf_append:
    test rdx, rdx
    jz .Lq_buf_ok
    push rbx
    push r12
    push r13
    push r14
    sub rsp, 8
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov rax, [rbx+8]
    add rax, r13
    cmp rax, [rbx+16]
    jbe .Lq_buf_copy
    mov r14, [rbx+16]
    test r14, r14
    jnz .Lq_buf_grow
    mov r14, 256
.Lq_buf_grow:
    cmp r14, rax
    jae .Lq_buf_realloc
    shl r14, 1
    jmp .Lq_buf_grow
.Lq_buf_realloc:
    mov rdi, [rbx]
    mov rsi, r14
    call realloc@PLT
    test rax, rax
    jz .Lq_buf_fail
    mov [rbx], rax
    mov [rbx+16], r14
.Lq_buf_copy:
    mov rdi, [rbx]
    add rdi, [rbx+8]
    mov rsi, r12
    mov rdx, r13
    call memcpy@PLT
    add [rbx+8], r13
    mov eax, 1
    jmp .Lq_buf_out
.Lq_buf_fail:
    xor eax, eax
.Lq_buf_out:
    add rsp, 8
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lq_buf_ok:
    mov eax, 1
    ret|}
(* .Lq_list_push: rdi=&triple(arr,len,cap) rsi=obj
         -> eax 1/0 *)
; {|.Lq_list_push:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    mov rax, [rbx+8]
    cmp rax, [rbx+16]
    jb .Lq_list_store
    mov r13, [rbx+16]
    test r13, r13
    jz .Lq_list_cap16
    shl r13, 1
    jmp .Lq_list_realloc
.Lq_list_cap16:
    mov r13, 16
.Lq_list_realloc:
    mov rdi, [rbx]
    lea rsi, [r13*8]
    call realloc@PLT
    test rax, rax
    jz .Lq_list_fail
    mov [rbx], rax
    mov [rbx+16], r13
.Lq_list_store:
    mov rax, [rbx]
    mov rcx, [rbx+8]
    mov [rax+rcx*8], r12
    inc qword ptr [rbx+8]
    mov eax, 1
    jmp .Lq_list_out
.Lq_list_fail:
    xor eax, eax
.Lq_list_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_list_remove: rdi=&triple rsi=obj, remove first *)
; {|.Lq_list_remove:
    mov rax, [rdi]
    xor ecx, ecx
.Lq_lr_loop:
    cmp rcx, [rdi+8]
    jae .Lq_lr_done
    cmp [rax+rcx*8], rsi
    je .Lq_lr_found
    inc rcx
    jmp .Lq_lr_loop
.Lq_lr_found:
    lea rdx, [rcx+1]
.Lq_lr_shift:
    cmp rdx, [rdi+8]
    jae .Lq_lr_shrunk
    mov r8, [rax+rdx*8]
    mov [rax+rcx*8], r8
    inc rcx
    inc rdx
    jmp .Lq_lr_shift
.Lq_lr_shrunk:
    dec qword ptr [rdi+8]
.Lq_lr_done:
    ret|}
(* .Lq_reg_add: rdi=&triple rsi=obj rdx=base -> rax
         handle or 0 *)
; {|.Lq_reg_add:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r13, rdx
    call .Lq_list_push
    test eax, eax
    jz .Lq_reg_add_fail
    mov rax, [rbx+8]
    add rax, r13
    jmp .Lq_reg_add_out
.Lq_reg_add_fail:
    xor eax, eax
.Lq_reg_add_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_reg_get: rdi=&triple rsi=handle rdx=base -> rax
         obj or 0 *)
; {|.Lq_reg_get:
    mov rax, rsi
    sub rax, rdx
    dec rax
    cmp rax, [rdi+8]
    jae .Lq_reg_get_bad
    mov rcx, [rdi]
    mov rax, [rcx+rax*8]
    ret
.Lq_reg_get_bad:
    xor eax, eax
    ret|}
(* .Lq_reg_clear: rdi=&triple rsi=handle rdx=base *)
; {|.Lq_reg_clear:
    mov rax, rsi
    sub rax, rdx
    dec rax
    cmp rax, [rdi+8]
    jae .Lq_reg_clear_done
    mov rcx, [rdi]
    mov qword ptr [rcx+rax*8], 0
.Lq_reg_clear_done:
    ret|}
(* .Lq_ep_of / .Lq_conn_of: rdi=handle -> rax obj/0 *)
; {|.Lq_ep_of:
    mov rsi, rdi
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1664]
    mov edx, 1048576
    jmp .Lq_reg_get
.Lq_conn_of:
    mov rsi, rdi
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1688]
    mov edx, 2097152
    jmp .Lq_reg_get|}
(* .Lq_raw_get: rdi=qc rsi=sid -> rax stream/0 *)
; {|.Lq_raw_get:
    mov rax, [rdi+368]
.Lq_raw_get_loop:
    test rax, rax
    jz .Lq_raw_get_done
    cmp [rax], rsi
    je .Lq_raw_get_done
    mov rax, [rax+112]
    jmp .Lq_raw_get_loop
.Lq_raw_get_done:
    ret|}
(* .Lq_raw_ensure: rdi=qc rsi=sid -> rax stream/0 *)
; {|.Lq_raw_ensure:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    call .Lq_raw_get
    test rax, rax
    jnz .Lq_raw_ensure_out
    mov edi, 1
    mov esi, 128
    call calloc@PLT
    test rax, rax
    jz .Lq_raw_ensure_out
    mov [rax], r12
    mov rcx, [rbx+368]
    mov [rax+112], rcx
    mov [rbx+368], rax
.Lq_raw_ensure_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* callbacks *)
; {|.Lq_cb_get_conn:
    test rdi, rdi
    jz .Lq_cb_gc_bad
    mov rax, [rdi+8]
    test rax, rax
    jz .Lq_cb_gc_bad
    mov rax, [rax]
    ret
.Lq_cb_gc_bad:
    xor eax, eax
    ret
.Lq_cb_rand:
    jmp .Lq_random|}
(* cb_new_cid(conn,cid,token,cidlen,ud) *)
; {|.Lq_cb_new_cid:
    test rsi, rsi
    jz .Lq_cb_nc_bad
    cmp rcx, 20
    ja .Lq_cb_nc_bad
    push rbx
    push r12
    push r13
    mov rbx, rsi
    mov r12, rdx
    mov r13, rcx
    lea rdi, [rbx+8]
    mov rsi, rcx
    call .Lq_random
    mov [rbx], r13
    mov rdi, r12
    mov esi, 16
    call .Lq_random
    xor eax, eax
    pop r13
    pop r12
    pop rbx
    ret
.Lq_cb_nc_bad:
    mov rax, -1
    ret
.Lq_cb_handshake:
    test rsi, rsi
    jz .Lq_cb_hs_done
    mov qword ptr [rsi+352], 1
.Lq_cb_hs_done:
    xor eax, eax
    ret
.Lq_cb_acked:
    test r8, r8
    jz .Lq_cb_ack_ret
    cmp qword ptr [r8+376], 0
    je .Lq_cb_ack_ret
    mov rax, [r8+376]
    cmp qword ptr [rax], 0
    je .Lq_cb_ack_ret
    push rbx
    push r12
    push r13
    mov rbx, rax
    mov r12, rsi
    mov r13, rcx
    mov rdi, [rbx]
    mov rsi, r12
    mov rdx, r13
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+360]
    pop r13
    pop r12
    pop rbx
.Lq_cb_ack_ret:
    xor eax, eax
    ret|} ];
  (* cb_recv_stream(conn,flags,sid,off,data,n,ud,sud):
     ud at [rsp+8] on entry *)
  ins
    [ {|.Lq_cb_recv_stream:
    mov rax, [rsp+8]
    test rax, rax
    jz .Lq_cb_rs_ok0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, rax
    mov r12, rdi
    mov r13, rdx
    mov r14, r8
    mov r15, r9
    mov [rsp], rsi
    cmp qword ptr [rbx+376], 0
    je .Lq_cb_rs_raw
    mov rdi, [rbx+376]
    mov rsi, r13
    mov rdx, r14
    mov rcx, r15
    mov r8, [rsp]
    and r8, 1
    call .Lh3_feed
    jmp .Lq_cb_rs_out
.Lq_cb_rs_raw:
    mov rdi, rbx
    mov rsi, r13
    call .Lq_raw_ensure
    test rax, rax
    jz .Lq_cb_rs_fail
    mov [rsp+8], rax
    lea rdi, [rax+8]
    mov rsi, r14
    mov rdx, r15
    call .Lq_buf_append
    test eax, eax
    jz .Lq_cb_rs_fail
    test qword ptr [rsp], 1
    jz .Lq_cb_rs_extend
    mov rax, [rsp+8]
    mov qword ptr [rax+40], 1
.Lq_cb_rs_extend:
    test r15, r15
    jz .Lq_cb_rs_ok
    mov rdi, r12
    mov rsi, r13
    mov rdx, r15|} ];
  sym 4;
  ins [ "    mov rdi, r12"; "    mov rsi, r15" ];
  sym 3;
  ins
    [ {|.Lq_cb_rs_ok:
    xor eax, eax
    jmp .Lq_cb_rs_out
.Lq_cb_rs_fail:
    mov rax, -1
.Lq_cb_rs_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lq_cb_rs_ok0:
    xor eax, eax
    ret|}
(* cb_stream_close(conn,flags,sid,code,ud,sud) *)
; {|.Lq_cb_stream_close:
    test r8, r8
    jz .Lq_cb_sc_done
    push rbx
    push r12
    push r13
    mov rbx, r8
    mov r12, rdx
    mov r13, rcx
    mov rdi, rbx
    mov rsi, r12
    call .Lq_raw_get
    test rax, rax
    jz .Lq_cb_sc_h3
    mov qword ptr [rax+48], 1
.Lq_cb_sc_h3:
    cmp qword ptr [rbx+376], 0
    je .Lq_cb_sc_out
    mov rdi, [rbx+376]
    mov rsi, r12
    call .Lh3_get
    test rax, rax
    jz .Lq_cb_sc_close
    mov qword ptr [rax+64], 1
.Lq_cb_sc_close:
    mov rax, [rbx+376]
    cmp qword ptr [rax], 0
    je .Lq_cb_sc_out
    mov rdi, [rax]
    mov rsi, r12
    mov rdx, r13
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+408]
.Lq_cb_sc_out:
    pop r13
    pop r12
    pop rbx
.Lq_cb_sc_done:
    xor eax, eax
    ret|}
(* .Lq_make_callbacks: rdi=cbs[40] rsi=qc *)
; {|.Lq_make_callbacks:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    xor esi, esi
    mov edx, 320
    call memset@PLT
    lea r13, [rip + sa_quic_syms]
    cmp qword ptr [r12+56], 0
    je .Lq_mc_client
    mov rax, [r13+216]
    mov [rbx+8], rax
    jmp .Lq_mc_rest
.Lq_mc_client:
    mov rax, [r13+144]
    mov [rbx], rax
.Lq_mc_rest:
    mov rax, [r13+224]
    mov [rbx+16], rax
    mov rax, [r13+232]
    mov [rbx+104], rax
    mov rax, [r13+176]
    mov [rbx+40], rax
    mov rax, [r13+152]
    mov [rbx+48], rax
    mov rax, [r13+208]
    mov [rbx+56], rax
    mov rax, [r13+240]
    mov [rbx+152], rax
    mov rax, [r13+160]
    mov [rbx+232], rax
    mov rax, [r13+168]
    mov [rbx+240], rax
    mov rax, [r13+184]
    mov [rbx+272], rax
    mov rax, [r13+248]
    mov [rbx+288], rax
    lea rax, [rip + .Lq_cb_handshake]
    mov [rbx+24], rax
    lea rax, [rip + .Lq_cb_recv_stream]
    mov [rbx+64], rax
    lea rax, [rip + .Lq_cb_acked]
    mov [rbx+72], rax
    lea rax, [rip + .Lq_cb_stream_close]
    mov [rbx+88], rax
    lea rax, [rip + .Lq_cb_rand]
    mov [rbx+128], rax
    lea rax, [rip + .Lq_cb_new_cid]
    mov [rbx+136], rax
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_build_settings: rdi=buf[184] *)
; {|.Lq_build_settings:
    push rbx
    mov rbx, rdi
    xor esi, esi
    mov edx, 184
    call memset@PLT
    mov edi, 1
    mov rsi, rbx|} ];
  sym 16;
  ins
    [ {|    call .Lq_now_ns
    mov [rbx+48], rax
    pop rbx
    ret|}
(* .Lq_build_tp: rdi=buf[344] rsi=orig cid or 0 *)
; {|.Lq_build_tp:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    xor esi, esi
    mov edx, 344
    call memset@PLT
    mov edi, 1
    mov rsi, rbx|} ];
  sym 17;
  ins
    [ {|    mov qword ptr [rbx+192], 1048576
    mov qword ptr [rbx+200], 1048576
    mov qword ptr [rbx+208], 262144
    mov qword ptr [rbx+216], 4194304
    mov qword ptr [rbx+224], 100
    mov qword ptr [rbx+232], 100
    mov rax, 30000000000
    mov [rbx+240], rax
    mov qword ptr [rbx+256], 4
    test r12, r12
    jz .Lq_tp_done
    mov rax, [r12]
    mov [rbx+96], rax
    lea rdi, [rbx+104]
    lea rsi, [r12+8]
    mov edx, 20
    call memcpy@PLT
.Lq_tp_done:
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_path: rdi=dst[40] rsi=qc *)
; {|.Lq_path:
    lea rax, [rsi+64]
    mov [rdi], rax
    mov rax, [rsi+320]
    mov [rdi+8], rax
    lea rax, [rsi+192]
    mov [rdi+16], rax
    mov rax, [rsi+328]
    mov [rdi+24], rax
    mov qword ptr [rdi+32], 0
    ret|}
(* .Lq_send_packet: rdi=qc rsi=buf rdx=n *)
; {|.Lq_send_packet:
    cmp qword ptr [rdi+48], 0
    je .Lq_sp_unconnected
    mov rdi, [rdi+40]
    xor ecx, ecx
    xor r8d, r8d
    xor r9d, r9d
    jmp sendto@PLT
.Lq_sp_unconnected:
    mov r9, [rdi+328]
    lea r8, [rdi+192]
    mov rdi, [rdi+40]
    xor ecx, ecx
    jmp sendto@PLT|} ];
  (* .Lq_flush_writes: rdi=qc.  Raw half of flush_writes in
     quic_stubs.c (fin_pending continuation first, then first
     stream with data or a pending fin). *)
  ins
    [ {|.Lq_flush_writes:
    cmp qword ptr [rdi], 0
    je .Lq_fw_ret0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 1600
    mov rbx, rdi
    mov qword ptr [rsp+1520], 0
.Lq_fw_loop:
    cmp qword ptr [rsp+1520], 512
    jae .Lq_fw_done
    mov qword ptr [rsp+1496], 0
    mov qword ptr [rsp+1504], 0
    mov qword ptr [rsp+1512], 0
    mov qword ptr [rsp+1528], 0
    mov qword ptr [rsp+1576], 0
    mov qword ptr [rsp+1536], -1
    mov qword ptr [rsp+1544], 1
    mov qword ptr [rsp+1552], 0
    mov qword ptr [rsp+1560], 0
    mov qword ptr [rsp+1568], 0
    mov qword ptr [rsp+1584], 0
    mov qword ptr [rsp+1592], 0
    cmp qword ptr [rbx+376], 0
    jne .Lq_fw_h3
    mov rax, [rbx+368]
.Lq_fw_cont_scan:
    test rax, rax
    jz .Lq_fw_select
    cmp qword ptr [rax+104], 0
    jne .Lq_fw_cont_found
    mov rax, [rax+112]
    jmp .Lq_fw_cont_scan
.Lq_fw_cont_found:
    mov [rsp+1576], rax
    jmp .Lq_fw_write
.Lq_fw_select:
    mov rax, [rbx+368]
.Lq_fw_sel_loop:
    test rax, rax
    jz .Lq_fw_write
    cmp qword ptr [rax+96], 0
    jne .Lq_fw_sel_next
    mov rcx, [rax+64]
    sub rcx, [rax+80]
    test rcx, rcx
    jz .Lq_fw_sel_fin
    mov [rsp+1528], rax
    mov rcx, [rax]
    mov [rsp+1536], rcx
    mov rcx, [rax+56]
    add rcx, [rax+80]
    mov [rsp+1560], rcx
    mov rcx, [rax+64]
    sub rcx, [rax+80]
    mov [rsp+1568], rcx
    mov [rsp+1552], rcx
    lea rcx, [rsp+1560]
    mov [rsp+1584], rcx
    mov qword ptr [rsp+1592], 1
    cmp qword ptr [rax+88], 0
    je .Lq_fw_write
    or qword ptr [rsp+1544], 2
    jmp .Lq_fw_write
.Lq_fw_sel_fin:
    cmp qword ptr [rax+88], 0
    je .Lq_fw_sel_next
    cmp qword ptr [rax+104], 0
    jne .Lq_fw_sel_next
    mov [rsp+1528], rax
    mov rcx, [rax]
    mov [rsp+1536], rcx
    lea rcx, [rsp+1560]
    mov [rsp+1584], rcx
    mov qword ptr [rsp+1592], 1
    mov qword ptr [rsp+1544], 2
    jmp .Lq_fw_write
.Lq_fw_sel_next:
    mov rax, [rax+112]
    jmp .Lq_fw_sel_loop
.Lq_fw_write:
    lea rdi, [rsp+1456]
    mov rsi, rbx
    call .Lq_path
    call .Lq_now_ns
    push rax
    push qword ptr [rsp+1592+8]
    push qword ptr [rsp+1584+16]
    push qword ptr [rsp+1536+24]
    push qword ptr [rsp+1544+32]
    lea rax, [rsp+1512+40]
    push rax
    mov rdi, [rbx]
    lea rsi, [rsp+1456+48]
    mov edx, 1
    lea rcx, [rsp+1496+48]
    lea r8, [rsp+48]
    mov r9, 1452|} ];
  sym 15;
  ins
    [ {|    add rsp, 48
    cmp rax, -240
    je .Lq_fw_would_block
    test rax, rax
    jle .Lq_fw_done
    mov r12, rax
    cmp qword ptr [rsp+1576], 0
    je .Lq_fw_target_done
    mov rax, [rsp+1576]
    mov qword ptr [rax+104], 0
    mov qword ptr [rax+96], 1
    jmp .Lq_fw_send
.Lq_fw_target_done:
    cmp qword ptr [rsp+1528], 0
    je .Lq_fw_send
    mov rax, [rsp+1528]
    mov rcx, [rsp+1512]
    test rcx, rcx
    jle .Lq_fw_fin_check
    add [rax+80], rcx
.Lq_fw_fin_check:
    test qword ptr [rsp+1544], 2
    jz .Lq_fw_send
    mov rcx, [rax+80]
    cmp rcx, [rax+64]
    jb .Lq_fw_send
    mov qword ptr [rax+96], 1
.Lq_fw_send:
    mov rdi, rbx
    lea rsi, [rsp]
    mov rdx, r12
    call .Lq_send_packet
    inc qword ptr [rsp+1520]
    jmp .Lq_fw_loop
.Lq_fw_would_block:
    cmp qword ptr [rsp+1528], 0
    je .Lq_fw_wb_next
    mov rax, [rsp+1528]
    mov rcx, [rsp+1512]
    test rcx, rcx
    jle .Lq_fw_wb_fin
    add [rax+80], rcx
.Lq_fw_wb_fin:
    test qword ptr [rsp+1544], 2
    jz .Lq_fw_wb_next
    mov rcx, [rsp+1512]
    cmp rcx, [rsp+1552]
    jl .Lq_fw_wb_next
    mov qword ptr [rax+104], 1
.Lq_fw_wb_next:
    inc qword ptr [rsp+1520]
    jmp .Lq_fw_loop
.Lq_fw_h3:
    lea rdi, [rsp+1456]
    mov rsi, rbx
    call .Lq_path
    mov rdi, [rbx+376]
    lea rsi, [rsp+1456]
    lea rdx, [rsp+1496]
    lea rcx, [rsp]
    mov r8, 1452
    lea r9, [rsp+1512]
    call .Lh3_write_step
    cmp rax, -2000000002
    je .Lq_fw_h3_blocked
    test rax, rax
    jle .Lq_fw_done
    mov r12, rax
    jmp .Lq_fw_send
.Lq_fw_h3_blocked:
    call .Lq_now_ns
    push rax
    push 0
    push 0
    push -1
    push 1
    lea rax, [rsp+1512+40]
    push rax
    mov rdi, [rbx]
    lea rsi, [rsp+1456+48]
    mov edx, 1
    lea rcx, [rsp+1496+48]
    lea r8, [rsp+48]
    mov r9, 1452
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+120]
    add rsp, 48
    test rax, rax
    jle .Lq_fw_done
    mov r12, rax
    jmp .Lq_fw_send
.Lq_fw_done:
    add rsp, 1600
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
.Lq_fw_ret0:
    ret|}
(* .Lq_drive_timers: rdi=qc *)
; {|.Lq_drive_timers:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    cmp qword ptr [rbx], 0
    je .Lq_dt_flush
    call .Lq_now_ns
    mov r12, rax
    mov rdi, [rbx]|} ];
  sym 5;
  ins
    [ {|    cmp rax, r12
    ja .Lq_dt_flush
    mov rdi, [rbx]
    mov rsi, r12|} ];
  sym 6;
  ins
    [ {|.Lq_dt_flush:
    cmp qword ptr [rbx+376], 0
    je .Lq_dt_flush2
    mov rdi, [rbx+376]
    call .Lh3_maybe_bind
.Lq_dt_flush2:
    mov rdi, rbx
    call .Lq_flush_writes
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* .Lq_gnu_alpn: rdi=session rsi=alpn rdx=len -> eax 1/0 *)
  ins
    [ {|.Lq_gnu_alpn:
    push rbx
    sub rsp, 16
    mov [rsp], rsi
    mov [rsp+8], edx
    mov rbx, rdi
    lea rsi, [rsp]
    mov edx, 1
    mov ecx, 1|} ];
  sym 32;
  ins
    [ {|    test eax, eax
    sete al
    movzx eax, al
    add rsp, 16
    pop rbx
    ret|}
(* .Lq_gnu_client: rdi=qc rsi=sni_z rdx=ca_z rcx=alpn
         r8=alpn_len -> eax 1/0 *)
; {|.Lq_gnu_client:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov qword ptr [rsp], 0
    mov qword ptr [rsp+8], 0
    lea rdi, [rsp]|} ];
  sym 33;
  ins
    [ {|    test eax, eax
    jnz .Lq_gc_fail
    cmp byte ptr [r13], 0
    je .Lq_gc_system
    mov rdi, [rsp]
    mov rsi, r13
    mov edx, 1|} ];
  sym 37;
  ins
    [ {|    test eax, eax
    js .Lq_gc_fail
    jmp .Lq_gc_init
.Lq_gc_system:
    mov rdi, [rsp]|} ];
  sym 36;
  ins
    [ {|    test eax, eax
    js .Lq_gc_fail
.Lq_gc_init:
    lea rdi, [rsp+8]
    mov esi, 2|} ];
  sym 40;
  ins
    [ "    test eax, eax";
      "    jnz .Lq_gc_fail";
      "    mov rdi, [rsp+8]" ];
  sym 24;
  ins
    [ {|    test eax, eax
    jnz .Lq_gc_fail
    mov rdi, [rsp+8]
    lea rsi, [rip + .Lq_gtls_priority]
    xor edx, edx|} ];
  sym 41;
  ins
    [ {|    test eax, eax
    jnz .Lq_gc_fail
    mov rdi, [rsp+8]
    lea rsi, [rbx+24]|} ];
  sym 43;
  ins
    [ "    mov rdi, [rsp+8]";
      "    mov esi, 1";
      "    mov rdx, [rsp]" ];
  sym 38;
  ins
    [ {|    test eax, eax
    jnz .Lq_gc_fail
    mov rdi, [rsp+8]
    mov rsi, r14
    mov rdx, r15
    call .Lq_gnu_alpn
    test eax, eax
    jz .Lq_gc_fail
    cmp byte ptr [r12], 0
    je .Lq_gc_ok
    mov rdi, r12
    call strlen@PLT
    mov rdx, r12
    mov rcx, rax
    mov rdi, [rsp+8]
    mov esi, 1|} ];
  sym 42;
  ins
    [ {|    mov rdi, r12
    call strdup@PLT
    test rax, rax
    jz .Lq_gc_fail
    mov [rbx+344], rax
    mov rdi, [rsp+8]
    mov rsi, rax
    xor edx, edx|} ];
  sym 44;
  ins
    [ {|.Lq_gc_ok:
    mov rax, [rsp+8]
    mov [rbx+8], rax
    mov rax, [rsp]
    mov [rbx+16], rax
    mov eax, 1
    jmp .Lq_gc_out
.Lq_gc_fail:
    cmp qword ptr [rsp+8], 0
    je .Lq_gc_fail_cred
    mov rdi, [rsp+8]|} ];
  sym 39;
  ins
    [ {|.Lq_gc_fail_cred:
    cmp qword ptr [rsp], 0
    je .Lq_gc_fail_sni
    mov rdi, [rsp]|} ];
  sym 34;
  ins
    [ {|.Lq_gc_fail_sni:
    mov rdi, [rbx+344]
    call free@PLT
    mov qword ptr [rbx+344], 0
    xor eax, eax
.Lq_gc_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_gnu_server: rdi=qc rsi=cred rdx=alpn rcx=len *)
; {|.Lq_gnu_server:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov qword ptr [rsp], 0
    lea rdi, [rsp]
    mov esi, 1|} ];
  sym 40;
  ins
    [ "    test eax, eax";
      "    jnz .Lq_gs_fail0";
      "    mov rdi, [rsp]" ];
  sym 25;
  ins
    [ {|    test eax, eax
    jnz .Lq_gs_fail
    mov rdi, [rsp]
    lea rsi, [rip + .Lq_gtls_priority]
    xor edx, edx|} ];
  sym 41;
  ins
    [ {|    test eax, eax
    jnz .Lq_gs_fail
    mov rdi, [rsp]
    lea rsi, [rbx+24]|} ];
  sym 43;
      ins
    [ "    mov rdi, [rsp]";
      "    mov esi, 1";
      "    mov rdx, r12" ];
  sym 38;
  ins
    [ {|    test eax, eax
    jnz .Lq_gs_fail
    mov rdi, [rsp]
    mov rsi, r13
    mov rdx, r14
    call .Lq_gnu_alpn
    test eax, eax
    jz .Lq_gs_fail
    mov rax, [rsp]
    mov [rbx+8], rax
    mov eax, 1
    jmp .Lq_gs_out
.Lq_gs_fail:
    mov rdi, [rsp]|} ];
  sym 39;
  ins
    [ {|.Lq_gs_fail0:
    xor eax, eax
.Lq_gs_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_destroy_conn: rdi=qc esi=send_close.  Symbol
         calls are guarded so destroying after an env-change
         reload (symbols cleared) cannot call through null. *)
; {|.Lq_destroy_conn:
    push rbx
    push r12
    push r13
    sub rsp, 1552
    mov rbx, rdi
    mov r12d, esi
    cmp qword ptr [rbx+376], 0
    je .Lq_dc_h3_done
    mov rdi, [rbx+376]
    call .Lh3_destroy
.Lq_dc_h3_done:
    cmp qword ptr [rbx], 0
    je .Lq_dc_session
    test r12d, r12d
    jz .Lq_dc_del
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+112], 0
    je .Lq_dc_del
    lea rdi, [rsp+1456]
    mov rsi, rbx
    call .Lq_path
    mov qword ptr [rsp+1496], 0
    mov qword ptr [rsp+1504], 0
    mov qword ptr [rsp+1512], 0
    mov qword ptr [rsp+1520], 0
    mov qword ptr [rsp+1528], 0
    mov qword ptr [rsp+1536], 0
    mov qword ptr [rsp+1544], 0
    call .Lq_now_ns
    push rax
    lea rax, [rsp+1512+8]
    push rax
    mov rdi, [rbx]
    lea rsi, [rsp+1456+16]
    mov edx, 1
    lea rcx, [rsp+1496+16]
    lea r8, [rsp+16]
    mov r9, 1452
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+112]
    add rsp, 16
    test rax, rax
    jle .Lq_dc_del
    mov rdi, rbx
    lea rsi, [rsp]
    mov rdx, rax
    call .Lq_send_packet
.Lq_dc_del:
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+16], 0
    je .Lq_dc_session
    mov rdi, [rbx]
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+16]
.Lq_dc_session:
    cmp qword ptr [rbx+8], 0
    je .Lq_dc_sni
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+312], 0
    je .Lq_dc_sni
    mov rdi, [rbx+8]
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+312]
.Lq_dc_sni:
    mov rdi, [rbx+344]
    call free@PLT
    cmp qword ptr [rbx+16], 0
    je .Lq_dc_streams
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+272], 0
    je .Lq_dc_streams
    mov rdi, [rbx+16]
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+272]
.Lq_dc_streams:
    mov r13, [rbx+368]
.Lq_dc_stream_loop:
    test r13, r13
    jz .Lq_dc_fd
    mov r12, [r13+112]
    mov rdi, [r13+8]
    call free@PLT
    mov rdi, [r13+56]
    call free@PLT
    mov rdi, r13
    call free@PLT
    mov r13, r12
    jmp .Lq_dc_stream_loop
.Lq_dc_fd:
    cmp qword ptr [rbx+48], 0
    je .Lq_dc_reg
    mov rdi, [rbx+40]
    call close@PLT
.Lq_dc_reg:
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1688]
    mov rsi, [rbx+392]
    mov edx, 2097152
    call .Lq_reg_clear
    mov rdi, rbx
    call free@PLT
    add rsp, 1552
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_destroy_listener: rdi=listener *)
; {|.Lq_destroy_listener:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    xor r12d, r12d
.Lq_dl_loop:
    cmp r12, [rbx+160]
    jae .Lq_dl_free
    mov rax, [rbx+152]
    mov rdi, [rax+r12*8]
    xor esi, esi
    call .Lq_destroy_conn
    inc r12
    jmp .Lq_dl_loop
.Lq_dl_free:
    mov rdi, [rbx+152]
    call free@PLT
    mov rdi, [rbx+176]
    call free@PLT
    cmp qword ptr [rbx+8], 0
    je .Lq_dl_close
    lea rax, [rip + sa_quic_syms]
    cmp qword ptr [rax+272], 0
    je .Lq_dl_close
    mov rdi, [rbx+8]
    lea rax, [rip + sa_quic_syms]
    call qword ptr [rax+272]
.Lq_dl_close:
    mov rdi, [rbx]
    call close@PLT
    mov rdi, rbx
    call free@PLT
    pop r13
    pop r12
    pop rbx
    ret
.Lq_udp_socket:
    mov edi, 2
    mov esi, 526338
    xor edx, edx
    jmp socket@PLT|}
(* .Lq_resolve: rdi=host_z esi=port rdx=out[16] -> eax *)
; {|.Lq_resolve:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 112
    mov rbx, rdi
    mov r12d, esi
    mov r13, rdx
    mov qword ptr [r13], 0
    mov qword ptr [r13+8], 0
    mov word ptr [r13], 2
    mov eax, r12d
    xchg ah, al
    mov [r13+2], ax
    mov edi, 2
    mov rsi, rbx
    lea rdx, [r13+4]
    call inet_pton@PLT
    cmp eax, 1
    je .Lq_res_ok
    mov rdi, rbx
    lea rsi, [rip + .Lq_localhost]
    call strcmp@PLT
    test eax, eax
    jnz .Lq_res_dns
    mov edi, 2
    lea rsi, [rip + .Lq_loopback]
    lea rdx, [r13+4]
    call inet_pton@PLT
    jmp .Lq_res_ok
.Lq_res_dns:
    lea rdi, [rsp]
    xor esi, esi
    mov edx, 48
    call memset@PLT
    mov dword ptr [rsp+4], 2
    mov dword ptr [rsp+8], 2
    mov dword ptr [rsp+12], 17
    lea rdi, [rsp+56]
    mov esi, 16
    lea rdx, [rip + .Lq_fmt_d]
    mov ecx, r12d
    xor eax, eax
    call snprintf@PLT
    mov qword ptr [rsp+48], 0
    mov rdi, rbx
    lea rsi, [rsp+56]
    lea rdx, [rsp]
    lea rcx, [rsp+48]
    call getaddrinfo@PLT
    test eax, eax
    jnz .Lq_res_fail
    mov rax, [rsp+48]
    test rax, rax
    jz .Lq_res_fail
    mov rsi, [rax+24]
    mov rdi, r13
    mov edx, 16
    call memcpy@PLT
    mov rdi, [rsp+48]
    call freeaddrinfo@PLT
.Lq_res_ok:
    mov eax, 1
    jmp .Lq_res_out
.Lq_res_fail:
    xor eax, eax
.Lq_res_out:
    add rsp, 112
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Lq_localhost: .asciz "localhost"
.Lq_loopback: .asciz "127.0.0.1"
.Lq_fmt_d: .asciz "%d"
.Lq_h3: .asciz "h3"
.Lq_gtls_priority: .asciz "NORMAL:-VERS-ALL:+VERS-TLS1.3:-CIPHER-ALL:+AES-128-GCM:+AES-256-GCM:+CHACHA20-POLY1305:+AES-128-CCM:-GROUP-ALL:+GROUP-SECP256R1:+GROUP-X25519:+GROUP-SECP384R1:+GROUP-SECP521R1:%DISABLE_TLS13_COMPAT_MODE"|} ];
  (* .Lq_create_server_conn: rdi=listener rsi=pkthd rdx=src
     rcx=src_len -> rax qc/0 *)
  ins
    [ {|.Lq_create_server_conn:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 944
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov edi, 1
    mov esi, 400
    call calloc@PLT
    test rax, rax
    jz .Lq_csc_fail0
    mov r15, rax
    mov rax, [rbx]
    mov [r15+40], rax
    mov qword ptr [r15+56], 1
    mov [r15+384], rbx|}
(* own connected socket bound to the listener port, as
         in quic_stubs.c (sandbox blocks unconnected sendto) *)
; {|    call .Lq_udp_socket
    test eax, eax
    js .Lq_csc_addrs
    mov [rsp+936], rax
    mov dword ptr [rsp+928], 1
    mov rdi, rax
    mov esi, 1
    mov edx, 2
    lea rcx, [rsp+928]
    mov r8, 4
    call setsockopt@PLT
    mov rdi, [rsp+936]
    mov esi, 1
    mov edx, 15
    lea rcx, [rsp+928]
    mov r8, 4
    call setsockopt@PLT
    mov rdi, [rsp+936]
    lea rsi, [rbx+16]
    mov rdx, [rbx+144]
    call bind@PLT
    test eax, eax
    jnz .Lq_csc_close_cfd
    mov rdi, [rsp+936]
    mov rsi, r13
    mov rdx, r14
    call connect@PLT
    test eax, eax
    jnz .Lq_csc_close_cfd
    mov rax, [rsp+936]
    mov [r15+40], rax
    mov qword ptr [r15+48], 1
    jmp .Lq_csc_addrs
.Lq_csc_close_cfd:
    mov rdi, [rsp+936]
    call close@PLT
.Lq_csc_addrs:
    lea rdi, [r15+64]
    lea rsi, [rbx+16]
    mov edx, 128
    call memcpy@PLT
    lea rdi, [r15+192]
    mov rsi, r13
    mov edx, 128
    call memcpy@PLT
    mov rax, [rbx+144]
    mov [r15+320], rax
    mov [r15+328], r14
    lea rax, [rip + .Lq_cb_get_conn]
    mov [r15+24], rax
    mov [r15+32], r15
    mov rdi, r15
    mov rsi, [rbx+8]
    lea rdx, [rip + .Lq_h3]
    mov ecx, 2
    call .Lq_gnu_server
    test eax, eax
    jz .Lq_csc_fail_free
    mov qword ptr [rsp+848], 8
    lea rdi, [rsp+856]
    mov esi, 8
    call .Lq_random
    mov rax, [rsp+856]
    mov [r15+336], rax
    lea rdi, [rsp]
    mov rsi, r15
    call .Lq_make_callbacks
    lea rdi, [rsp+320]
    call .Lq_build_settings
    lea rdi, [rsp+504]
    mov rsi, r12
    call .Lq_build_tp
    lea rdi, [rsp+880]
    mov rsi, r15
    call .Lq_path
    mov qword ptr [rsp+920], 0
    push 0
    push r15
    push 0
    lea rax, [rsp+504+24]
    push rax
    push 1
    lea rax, [rsp+320+40]
    push rax
    push 1
    lea rax, [rsp+56]
    push rax
    lea rdi, [rsp+920+64]
    lea rsi, [r12+32]
    lea rdx, [rsp+848+64]
    lea rcx, [rsp+880+64]
    mov r8d, [r12+104]
    mov r9, 1|} ];
  sym 10;
  ins
    [ {|    add rsp, 64
    test eax, eax
    jnz .Lq_csc_fail_session
    mov rax, [rsp+920]
    mov [r15], rax
    mov rdi, rax
    mov rsi, [r15+8]|} ];
  sym 11;
  ins
    [ {|    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1688]
    mov rsi, r15
    mov edx, 2097152
    call .Lq_reg_add
    test rax, rax
    jz .Lq_csc_fail_destroy
    mov [r15+392], rax
    lea rdi, [rbx+152]
    mov rsi, r15
    call .Lq_list_push
    test eax, eax
    jz .Lq_csc_fail_destroy
    lea rdi, [rbx+176]
    mov rsi, r15
    call .Lq_list_push
    test eax, eax
    jnz .Lq_csc_ok
    lea rdi, [rbx+152]
    mov rsi, r15
    call .Lq_list_remove
.Lq_csc_fail_destroy:
    mov rdi, r15
    xor esi, esi
    call .Lq_destroy_conn
    xor eax, eax
    jmp .Lq_csc_out
.Lq_csc_ok:
    mov rax, r15
    jmp .Lq_csc_out
.Lq_csc_fail_session:
    mov rdi, [r15+8]|} ];
  sym 39;
  ins
    [ {|.Lq_csc_fail_free:
    cmp qword ptr [r15+48], 0
    je .Lq_csc_free
    mov rdi, [r15+40]
    call close@PLT
.Lq_csc_free:
    mov rdi, r15
    call free@PLT
.Lq_csc_fail0:
    xor eax, eax
.Lq_csc_out:
    add rsp, 944
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* .Lq_route: rdi=listener rsi=cid8 -> rax qc/0 *)
; {|.Lq_route:
    mov rax, [rdi+152]
    xor ecx, ecx
    mov rdx, [rsi]
.Lq_route_loop:
    cmp rcx, [rdi+160]
    jae .Lq_route_bad
    mov r8, [rax+rcx*8]
    cmp [r8+336], rdx
    je .Lq_route_found
    inc rcx
    jmp .Lq_route_loop
.Lq_route_found:
    mov rax, r8
    ret
.Lq_route_bad:
    xor eax, eax
    ret|}
(* .Lq_dispatch: rdi=listener rsi=bytes rdx=n rcx=src
         r8=src_len *)
; {|.Lq_dispatch:
    test rdx, rdx
    jz .Lq_disp_ret0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 176
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov qword ptr [rsp+168], 0
    test byte ptr [r12], 128
    jz .Lq_disp_short
    lea rdi, [rsp]
    mov rsi, r12
    mov rdx, r13|} ];
  sym 0;
  ins
    [ {|    test eax, eax
    jnz .Lq_disp_done
    cmp dword ptr [rsp+104], 0
    je .Lq_disp_done
    cmp qword ptr [rsp], 8
    jne .Lq_disp_new
    mov rdi, rbx
    lea rsi, [rsp+8]
    call .Lq_route
    mov [rsp+168], rax
    test rax, rax
    jnz .Lq_disp_deliver
.Lq_disp_new:
    test byte ptr [r12], 48
    jnz .Lq_disp_done
    mov rdi, rbx
    lea rsi, [rsp]
    mov rdx, r14
    mov rcx, r15
    call .Lq_create_server_conn
    mov [rsp+168], rax
    jmp .Lq_disp_deliver
.Lq_disp_short:
    cmp r13, 9
    jb .Lq_disp_done
    mov rdi, rbx
    lea rsi, [r12+1]
    call .Lq_route
    mov [rsp+168], rax
.Lq_disp_deliver:
    cmp qword ptr [rsp+168], 0
    je .Lq_disp_done
    mov rax, [rsp+168]
    mov rax, [rax+368]
.Lq_disp_fin_scan:
    test rax, rax
    jz .Lq_disp_peer
    cmp qword ptr [rax+104], 0
    jne .Lq_disp_flush
    mov rax, [rax+112]
    jmp .Lq_disp_fin_scan
.Lq_disp_flush:
    mov rdi, [rsp+168]
    call .Lq_flush_writes
.Lq_disp_peer:
    mov rax, [rsp+168]
    lea rdi, [rax+192]
    mov rsi, r14
    mov edx, 128
    call memcpy@PLT
    mov rax, [rsp+168]
    mov [rax+328], r15
    lea rdi, [rsp+112]
    mov rsi, rax
    call .Lq_path
    mov qword ptr [rsp+152], 0
    mov qword ptr [rsp+160], 0
    call .Lq_now_ns
    push 0
    push rax
    mov rax, [rsp+168+16]
    mov rdi, [rax]
    lea rsi, [rsp+112+16]
    mov edx, 1
    lea rcx, [rsp+152+16]
    mov r8, r12
    mov r9, r13|} ];
  sym 9;
  ins
    [ {|    add rsp, 16
.Lq_disp_done:
    add rsp, 176
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
.Lq_disp_ret0:
    ret|} ];
  (* public surfaces; validation order mirrors interp dispatch
     in lib/interp.ml, then quic_stubs.c *)
  ins
    [ {|sa_std_quic_endpoint_create:
    test rdi, rdi
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov qword ptr [rbx], 0
    call .Lqdyn_ensure
    test eax, eax
    jz .Lq_ep_unsup
    mov edi, 1
    mov esi, 32
    call calloc@PLT
    test rax, rax
    jz .Lq_ep_nomem
    mov r12, rax
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1664]
    mov rsi, r12
    mov edx, 1048576
    call .Lq_reg_add
    test rax, rax
    jz .Lq_ep_reg_fail
    mov [rbx], rax
    xor eax, eax
    jmp .Lq_ep_out
.Lq_ep_reg_fail:
    mov rdi, r12
    call free@PLT
.Lq_ep_nomem:
    mov rax, -12
    jmp .Lq_ep_out
.Lq_ep_unsup:
    mov rax, -1
.Lq_ep_out:
    pop r13
    pop r12
    pop rbx
    ret
.Lq_bad22:
    mov rax, -22
    ret
sa_std_quic_endpoint_destroy:
    test rdi, rdi
    jz .Lq_ok0
    push rbx
    push r12
    push r13
    mov rbx, rdi
    call .Lq_ep_of
    test rax, rax
    jz .Lq_epd_bad
    mov r12, rax
    cmp qword ptr [r12], 0
    je .Lq_epd_clear
    mov rdi, [r12]
    call .Lq_destroy_listener
.Lq_epd_clear:
    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1664]
    mov rsi, rbx
    mov edx, 1048576
    call .Lq_reg_clear
    mov rdi, r12
    call free@PLT
    xor eax, eax
    jmp .Lq_epd_out
.Lq_epd_bad:
    mov rax, -22
.Lq_epd_out:
    pop r13
    pop r12
    pop rbx
    ret
.Lq_ok0:
    xor eax, eax
    ret
sa_std_quic_conn_close:
    test rdi, rdi
    jz .Lq_ok0
    push rbx
    push r12
    push r13
    call .Lq_conn_of
    test rax, rax
    jz .Lq_cc_bad
    mov rbx, rax
    cmp qword ptr [rbx+384], 0
    je .Lq_cc_destroy
    mov rax, [rbx+384]
    lea rdi, [rax+152]
    mov rsi, rbx
    call .Lq_list_remove
    mov rax, [rbx+384]
    lea rdi, [rax+176]
    mov rsi, rbx
    call .Lq_list_remove
.Lq_cc_destroy:
    mov rdi, rbx
    mov esi, 1
    call .Lq_destroy_conn
    xor eax, eax
    jmp .Lq_cc_out
.Lq_cc_bad:
    mov rax, -22
.Lq_cc_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* client_connect(ep,host,host_len,port,sni,sni_len,
         ca,ca_len,alpn,alpn_len,out); stack args at entry
         +8 ca +16 ca_len +24 alpn +32 alpn_len +40 out *)
; {|sa_std_quic_client_connect:
    mov rax, [rsp+40]
    test rax, rax
    jz .Lq_bad22
    mov qword ptr [rax], 0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 1120
    mov [rsp+1032], rsi
    mov [rsp+1040], rdx
    mov [rsp+1048], rcx
    mov [rsp+1056], r8
    mov [rsp+1064], r9
    mov rax, [rsp+1168]
    mov [rsp+1072], rax
    mov rax, [rsp+1176]
    mov [rsp+1080], rax
    mov rax, [rsp+1184]
    mov [rsp+1088], rax
    mov rax, [rsp+1192]
    mov [rsp+1096], rax
    mov rax, [rsp+1200]
    mov [rsp+1024], rax
    mov qword ptr [rsp+976], 0
    mov qword ptr [rsp+984], 0
    mov qword ptr [rsp+992], 0
    mov qword ptr [rsp+1000], 0
    mov qword ptr [rsp+1016], 0|}
(* string validation: len<=1MiB, ptr nonnull if len>0 *)
; {|    cmp qword ptr [rsp+1040], 1048576
    ja .Lq_cli_bad22
    cmp qword ptr [rsp+1064], 1048576
    ja .Lq_cli_bad22
    cmp qword ptr [rsp+1080], 1048576
    ja .Lq_cli_bad22
    cmp qword ptr [rsp+1096], 1048576
    ja .Lq_cli_bad22
    cmp qword ptr [rsp+1040], 0
    je .Lq_cli_bad22
    cmp qword ptr [rsp+1032], 0
    je .Lq_cli_bad22
    cmp qword ptr [rsp+1064], 0
    je .Lq_cli_sni_ok
    cmp qword ptr [rsp+1056], 0
    je .Lq_cli_bad22
.Lq_cli_sni_ok:
    cmp qword ptr [rsp+1080], 0
    je .Lq_cli_ca_ok
    cmp qword ptr [rsp+1072], 0
    je .Lq_cli_bad22
.Lq_cli_ca_ok:
    cmp qword ptr [rsp+1096], 0
    je .Lq_cli_alpn_ok
    cmp qword ptr [rsp+1088], 0
    je .Lq_cli_bad22
.Lq_cli_alpn_ok:
    cmp qword ptr [rsp+1048], 0
    jle .Lq_cli_bad22
    cmp qword ptr [rsp+1048], 65535
    jg .Lq_cli_bad22
    call .Lqdyn_ensure
    test eax, eax
    jz .Lq_cli_unsup
    cmp qword ptr [rsp+1064], 0
    jne .Lq_cli_sni_set
    mov rax, [rsp+1032]
    mov [rsp+1056], rax
    mov rax, [rsp+1040]
    mov [rsp+1064], rax
.Lq_cli_sni_set:
    cmp qword ptr [rsp+1096], 0
    jne .Lq_cli_dup
    lea rax, [rip + .Lq_h3]
    mov [rsp+1088], rax
    mov qword ptr [rsp+1096], 2
.Lq_cli_dup:
    mov rdi, [rsp+1032]
    mov rsi, [rsp+1040]
    call .Lq_dupz
    mov [rsp+976], rax
    test rax, rax
    jz .Lq_cli_nomem
    mov rdi, [rsp+1056]
    mov rsi, [rsp+1064]
    call .Lq_dupz
    mov [rsp+984], rax
    test rax, rax
    jz .Lq_cli_nomem
    mov rdi, [rsp+1072]
    mov rsi, [rsp+1080]
    call .Lq_dupz
    mov [rsp+992], rax
    test rax, rax
    jz .Lq_cli_nomem
    mov rdi, [rsp+1088]
    mov rsi, [rsp+1096]
    call .Lq_dupz
    mov [rsp+1000], rax
    test rax, rax
    jz .Lq_cli_nomem
    mov rdi, [rsp+976]
    mov esi, [rsp+1048]
    lea rdx, [rsp+952]
    call .Lq_resolve
    test eax, eax
    jz .Lq_cli_io
    call .Lq_udp_socket
    test eax, eax
    js .Lq_cli_io
    mov [rsp+1008], rax
    mov rdi, rax
    lea rsi, [rsp+952]
    mov edx, 16
    call connect@PLT
    test eax, eax
    jnz .Lq_cli_io_close
    mov edi, 1
    mov esi, 400
    call calloc@PLT
    test rax, rax
    jz .Lq_cli_nomem_close
    mov [rsp+1016], rax
    mov rbx, rax
    mov rax, [rsp+1008]
    mov [rbx+40], rax
    mov qword ptr [rbx+48], 1
    lea rdi, [rbx+192]
    lea rsi, [rsp+952]
    mov edx, 16
    call memcpy@PLT
    mov qword ptr [rbx+328], 16
    mov qword ptr [rbx+320], 128
    mov rdi, [rsp+1008]
    lea rsi, [rbx+64]
    lea rdx, [rbx+320]
    call getsockname@PLT
    test eax, eax
    jnz .Lq_cli_io_qc
    lea rax, [rip + .Lq_cb_get_conn]
    mov [rbx+24], rax
    mov [rbx+32], rbx
    mov rdi, rbx
    mov rsi, [rsp+984]
    mov rdx, [rsp+992]
    mov rcx, [rsp+1000]
    mov r8, [rsp+1096]
    call .Lq_gnu_client
    test eax, eax
    jz .Lq_cli_io_qc
    mov qword ptr [rsp+848], 8
    lea rdi, [rsp+856]
    mov esi, 8
    call .Lq_random
    mov qword ptr [rsp+880], 8
    lea rdi, [rsp+888]
    mov esi, 8
    call .Lq_random
    mov rax, [rsp+888]
    mov [rbx+336], rax
    lea rdi, [rsp]
    mov rsi, rbx
    call .Lq_make_callbacks
    lea rdi, [rsp+320]
    call .Lq_build_settings
    lea rdi, [rsp+504]
    xor esi, esi
    call .Lq_build_tp
    lea rdi, [rsp+912]
    mov rsi, rbx
    call .Lq_path
    mov qword ptr [rsp+968], 0
    push 0
    push rbx
    push 0
    lea rax, [rsp+504+24]
    push rax
    push 1
    lea rax, [rsp+320+40]
    push rax
    push 1
    lea rax, [rsp+56]
    push rax
    lea rdi, [rsp+968+64]
    lea rsi, [rsp+848+64]
    lea rdx, [rsp+880+64]
    lea rcx, [rsp+912+64]
    mov r8, 1
    mov r9, 1|} ];
  sym 1;
  ins
    [ {|    add rsp, 64
    test eax, eax
    jnz .Lq_cli_io_session
    mov rax, [rsp+968]
    mov [rbx], rax
    mov rdi, rax
    mov rsi, [rbx+8]|} ];
  sym 11;
  ins
    [ {|    lea rdi, [rip + sa_quic_state]
    lea rdi, [rdi+1688]
    mov rsi, rbx
    mov edx, 2097152
    call .Lq_reg_add
    test rax, rax
    jz .Lq_cli_nomem_destroy
    mov [rbx+392], rax
    mov rcx, [rsp+1024]
    mov [rcx], rax
    mov rdi, rbx
    call .Lq_flush_writes
    xor r12d, r12d
    jmp .Lq_cli_cleanup
.Lq_cli_io_session:
    mov rdi, [rbx+8]|} ];
  sym 39;
  ins
    [ "    cmp qword ptr [rbx+16], 0";
      "    je .Lq_cli_io_sni";
      "    mov rdi, [rbx+16]" ];
  sym 34;
  ins
    [ {|.Lq_cli_io_sni:
    mov rdi, [rbx+344]
    call free@PLT
.Lq_cli_io_qc:
    mov rdi, [rsp+1008]
    call close@PLT
    mov rdi, [rsp+1016]
    call free@PLT
    mov r12, -5
    jmp .Lq_cli_cleanup
.Lq_cli_nomem_destroy:
    mov rdi, rbx
    xor esi, esi
    call .Lq_destroy_conn
    mov r12, -12
    jmp .Lq_cli_cleanup
.Lq_cli_nomem_close:
    mov rdi, [rsp+1008]
    call close@PLT
    mov r12, -12
    jmp .Lq_cli_cleanup
.Lq_cli_io_close:
    mov rdi, [rsp+1008]
    call close@PLT
.Lq_cli_io:
    mov r12, -5
    jmp .Lq_cli_cleanup
.Lq_cli_nomem:
    mov r12, -12
    jmp .Lq_cli_cleanup
.Lq_cli_unsup:
    mov r12, -1
    jmp .Lq_cli_cleanup
.Lq_cli_bad22:
    mov r12, -22
.Lq_cli_cleanup:
    mov rdi, [rsp+976]
    call free@PLT
    mov rdi, [rsp+984]
    call free@PLT
    mov rdi, [rsp+992]
    call free@PLT
    mov rdi, [rsp+1000]
    call free@PLT
    mov rax, r12
    add rsp, 1120
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* server_listen(ep,port,cert,cert_len,key,key_len) *)
; {|sa_std_quic_server_listen:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 80
    mov rbx, rdi
    mov r12d, esi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov [rsp+64], r9
    mov qword ptr [rsp], 0
    mov qword ptr [rsp+8], 0
    mov qword ptr [rsp+16], 0
    mov qword ptr [rsp+32], 0
    cmp r14, 1
    jb .Lq_srv_bad22
    cmp r14, 1048576
    ja .Lq_srv_bad22
    test r13, r13
    jz .Lq_srv_bad22
    cmp qword ptr [rsp+64], 1
    jb .Lq_srv_bad22
    cmp qword ptr [rsp+64], 1048576
    ja .Lq_srv_bad22
    test r15, r15
    jz .Lq_srv_bad22
    cmp r12, 1
    jb .Lq_srv_bad22
    cmp r12, 65535
    ja .Lq_srv_bad22
    mov rdi, rbx
    call .Lq_ep_of
    test rax, rax
    jz .Lq_srv_bad22
    cmp qword ptr [rax], 0
    jne .Lq_srv_bad22
    mov [rsp+40], rax
    call .Lqdyn_ensure
    test eax, eax
    jz .Lq_srv_unsup
    mov rdi, r13
    mov rsi, r14
    call .Lq_dupz
    mov [rsp], rax
    test rax, rax
    jz .Lq_srv_nomem
    mov rdi, r15
    mov rsi, [rsp+64]
    call .Lq_dupz
    mov [rsp+8], rax
    test rax, rax
    jz .Lq_srv_nomem
    lea rdi, [rsp+16]|} ];
  sym 33;
  ins
    [ {|    test eax, eax
    jnz .Lq_srv_io
    mov rdi, [rsp+16]
    mov rsi, [rsp]
    mov rdx, [rsp+8]
    mov ecx, 1|} ];
  sym 35;
  ins
    [ {|    test eax, eax
    js .Lq_srv_io_cred
    call .Lq_udp_socket
    test eax, eax
    js .Lq_srv_io_cred
    mov [rsp+24], rax
    mov dword ptr [rsp+72], 1
    mov rdi, rax
    mov esi, 1
    mov edx, 2
    lea rcx, [rsp+72]
    mov r8, 4
    call setsockopt@PLT
    mov rdi, [rsp+24]
    mov esi, 1
    mov edx, 15
    lea rcx, [rsp+72]
    mov r8, 4
    call setsockopt@PLT
    mov qword ptr [rsp+48], 0
    mov qword ptr [rsp+56], 0
    mov word ptr [rsp+48], 2
    mov eax, r12d
    xchg ah, al
    mov [rsp+50], ax
    mov rdi, [rsp+24]
    lea rsi, [rsp+48]
    mov edx, 16
    call bind@PLT
    test eax, eax
    jnz .Lq_srv_io_close
    mov edi, 1
    mov esi, 208
    call calloc@PLT
    test rax, rax
    jz .Lq_srv_nomem_close
    mov [rsp+32], rax
    mov rcx, [rsp+24]
    mov [rax], rcx
    mov rcx, [rsp+16]
    mov [rax+8], rcx
    mov qword ptr [rax+144], 128
    mov rdi, [rsp+24]
    lea rsi, [rax+16]
    lea rdx, [rax+144]
    call getsockname@PLT
    test eax, eax
    jnz .Lq_srv_io_listener
    mov rax, [rsp+40]
    mov rcx, [rsp+32]
    mov [rax], rcx
    mov qword ptr [rsp+16], 0
    mov qword ptr [rsp+32], 0
    xor r12d, r12d
    jmp .Lq_srv_cleanup
.Lq_srv_io_listener:
    mov rdi, [rsp+32]
    call free@PLT
.Lq_srv_io_close:
    mov rdi, [rsp+24]
    call close@PLT
.Lq_srv_io_cred:
    cmp qword ptr [rsp+16], 0
    je .Lq_srv_io
    mov rdi, [rsp+16]|} ];
  sym 34;
  ins
    [ {|    mov qword ptr [rsp+16], 0
.Lq_srv_io:
    mov r12, -5
    jmp .Lq_srv_cleanup
.Lq_srv_nomem_close:
    mov rdi, [rsp+24]
    call close@PLT
    cmp qword ptr [rsp+16], 0
    je .Lq_srv_nomem
    mov rdi, [rsp+16]|} ];
  sym 34;
  ins
    [ {|    mov qword ptr [rsp+16], 0
.Lq_srv_nomem:
    mov r12, -12
    jmp .Lq_srv_cleanup
.Lq_srv_unsup:
    mov r12, -1
    jmp .Lq_srv_cleanup
.Lq_srv_bad22:
    mov r12, -22
.Lq_srv_cleanup:
    mov rdi, [rsp]
    call free@PLT
    mov rdi, [rsp+8]
    call free@PLT
    mov rax, r12
    add rsp, 80
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  ins
    [ (* server_poll(ep,timeout_ms) *)
{|sa_std_quic_server_poll:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 272
    mov r12d, esi
    cmp r12, 2147483647
    jbe .Lq_sp_timeout_ok
    mov r12, 2147483647
.Lq_sp_timeout_ok:
    call .Lq_ep_of
    test rax, rax
    jz .Lq_sp_bad22
    cmp qword ptr [rax], 0
    je .Lq_sp_bad22
    mov rbx, [rax]
    mov edi, 65536
    call malloc@PLT
    test rax, rax
    jz .Lq_sp_nomem
    mov [rsp+152], rax
    mov rax, [rbx]
    mov [rsp], eax
    mov word ptr [rsp+4], 1
    mov word ptr [rsp+6], 0
    lea rdi, [rsp]
    mov esi, 1
    mov rdx, r12
    call poll@PLT
    test eax, eax
    jns .Lq_sp_drain
    call __errno_location@PLT
    cmp dword ptr [rax], 4
    jne .Lq_sp_io
.Lq_sp_drain:
    mov qword ptr [rsp+160], 0
.Lq_sp_drain_loop:
    cmp qword ptr [rsp+160], 256
    jae .Lq_sp_owned
    mov qword ptr [rsp+144], 128
    mov rdi, [rbx]
    mov rsi, [rsp+152]
    mov edx, 65536
    xor ecx, ecx
    lea r8, [rsp+16]
    lea r9, [rsp+144]
    call recvfrom@PLT
    test rax, rax
    jle .Lq_sp_owned
    mov rdi, rbx
    mov rsi, [rsp+152]
    mov rdx, rax
    lea rcx, [rsp+16]
    mov r8, [rsp+144]
    call .Lq_dispatch
    inc qword ptr [rsp+160]
    jmp .Lq_sp_drain_loop
.Lq_sp_owned:
    mov qword ptr [rsp+160], 0
.Lq_sp_owned_loop:
    mov rax, [rsp+160]
    cmp rax, [rbx+160]
    jae .Lq_sp_drive
    mov rcx, [rbx+152]
    mov r13, [rcx+rax*8]
    cmp qword ptr [r13+48], 0
    je .Lq_sp_owned_next
    mov qword ptr [rsp+168], 0
.Lq_sp_owned_drain:
    cmp qword ptr [rsp+168], 256
    jae .Lq_sp_owned_next
    mov rdi, [r13+40]
    mov rsi, [rsp+152]
    mov edx, 65536
    xor ecx, ecx
    xor r8d, r8d
    xor r9d, r9d
    call recvfrom@PLT
    test rax, rax
    jle .Lq_sp_owned_next
    mov [rsp+176], rax
    lea rdi, [rsp+192]
    mov rsi, r13
    call .Lq_path
    mov qword ptr [rsp+232], 0
    mov qword ptr [rsp+240], 0
    call .Lq_now_ns
    push 0
    push rax
    mov rdi, [r13]
    lea rsi, [rsp+192+16]
    mov edx, 1
    lea rcx, [rsp+232+16]
    mov r8, [rsp+152+16]
    mov r9, [rsp+176+16]|} ];
  sym 9;
  ins
    [ {|    add rsp, 16
    inc qword ptr [rsp+168]
    jmp .Lq_sp_owned_drain
.Lq_sp_owned_next:
    inc qword ptr [rsp+160]
    jmp .Lq_sp_owned_loop
.Lq_sp_drive:
    mov qword ptr [rsp+160], 0
.Lq_sp_drive_loop:
    mov rax, [rsp+160]
    cmp rax, [rbx+160]
    jae .Lq_sp_ok
    mov rcx, [rbx+152]
    mov rdi, [rcx+rax*8]
    call .Lq_drive_timers
    inc qword ptr [rsp+160]
    jmp .Lq_sp_drive_loop
.Lq_sp_ok:
    xor r12d, r12d
    jmp .Lq_sp_free
.Lq_sp_io:
    mov r12, -5
.Lq_sp_free:
    mov rdi, [rsp+152]
    call free@PLT
    mov rax, r12
    jmp .Lq_sp_out
.Lq_sp_nomem:
    mov rax, -12
    jmp .Lq_sp_out
.Lq_sp_bad22:
    mov rax, -22
.Lq_sp_out:
    add rsp, 272
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* server_accept(ep,out) *)
; {|sa_std_quic_server_accept:
    test rsi, rsi
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    mov rbx, rsi
    mov qword ptr [rbx], 0
    call .Lq_ep_of
    test rax, rax
    jz .Lq_sa_bad22
    cmp qword ptr [rax], 0
    je .Lq_sa_bad22
    mov r12, [rax]
    cmp qword ptr [r12+184], 0
    je .Lq_sa_again
    mov rax, [r12+176]
    mov r13, [rax]
    mov rdi, rax
    lea rsi, [rax+8]
    mov rdx, [r12+184]
    dec rdx
    shl rdx, 3
    call memmove@PLT
    dec qword ptr [r12+184]
    mov rax, [r13+392]
    mov [rbx], rax
    xor eax, eax
    jmp .Lq_sa_out
.Lq_sa_again:
    mov rax, -11
    jmp .Lq_sa_out
.Lq_sa_bad22:
    mov rax, -22
.Lq_sa_out:
    pop r13
    pop r12
    pop rbx
    ret|}
(* conn_poll(conn,timeout_ms) *)
; {|sa_std_quic_conn_poll:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 272
    mov r12d, esi
    cmp r12, 2147483647
    jbe .Lq_cp_timeout_ok
    mov r12, 2147483647
.Lq_cp_timeout_ok:
    call .Lq_conn_of
    test rax, rax
    jz .Lq_cp_bad22
    mov rbx, rax
    call .Lqdyn_ensure
    test eax, eax
    jz .Lq_cp_unsup
    mov qword ptr [rsp+152], 0
    cmp qword ptr [rbx+56], 0
    je .Lq_cp_client
    cmp qword ptr [rbx+48], 0
    je .Lq_cp_drive
    mov edi, 65536
    call malloc@PLT
    test rax, rax
    jz .Lq_cp_nomem
    mov [rsp+152], rax
    mov qword ptr [rsp+160], 0
.Lq_cp_server_drain:
    cmp qword ptr [rsp+160], 256
    jae .Lq_cp_drive
    mov rdi, [rbx+40]
    mov rsi, [rsp+152]
    mov edx, 65536
    xor ecx, ecx
    xor r8d, r8d
    xor r9d, r9d
    call recvfrom@PLT
    test rax, rax
    jle .Lq_cp_drive
    mov [rsp+176], rax
    lea rdi, [rsp+192]
    mov rsi, rbx
    call .Lq_path
    mov qword ptr [rsp+232], 0
    mov qword ptr [rsp+240], 0
    call .Lq_now_ns
    push 0
    push rax
    mov rdi, [rbx]
    lea rsi, [rsp+192+16]
    mov edx, 1
    lea rcx, [rsp+232+16]
    mov r8, [rsp+152+16]
    mov r9, [rsp+176+16]|} ];
  sym 9;
  ins
    [ {|    add rsp, 16
    inc qword ptr [rsp+160]
    jmp .Lq_cp_server_drain
.Lq_cp_client:
    mov rdi, rbx
    call .Lq_flush_writes
    cmp qword ptr [rbx], 0
    je .Lq_cp_poll
    call .Lq_now_ns
    mov r13, rax
    mov rdi, [rbx]|} ];
  sym 5;
  ins
    [ {|    cmp rax, r13
    jbe .Lq_cp_wait0
    sub rax, r13
    xor edx, edx
    mov rcx, 1000000
    div rcx
    cmp rax, r12
    jae .Lq_cp_poll
    mov r12, rax
    jmp .Lq_cp_poll
.Lq_cp_wait0:
    xor r12d, r12d
.Lq_cp_poll:
    mov edi, 65536
    call malloc@PLT
    test rax, rax
    jz .Lq_cp_nomem
    mov [rsp+152], rax
    mov rax, [rbx+40]
    mov [rsp], eax
    mov word ptr [rsp+4], 1
    mov word ptr [rsp+6], 0
    lea rdi, [rsp]
    mov esi, 1
    mov rdx, r12
    call poll@PLT
    test eax, eax
    jns .Lq_cp_drain
    call __errno_location@PLT
    cmp dword ptr [rax], 4
    jne .Lq_cp_io
.Lq_cp_drain:
    mov qword ptr [rsp+160], 0
.Lq_cp_drain_loop:
    cmp qword ptr [rsp+160], 256
    jae .Lq_cp_drive
    mov rdi, [rbx+40]
    mov rsi, [rsp+152]
    mov edx, 65536
    xor ecx, ecx
    xor r8d, r8d
    xor r9d, r9d
    call recvfrom@PLT
    test rax, rax
    jle .Lq_cp_drive
    mov [rsp+176], rax
    lea rdi, [rsp+192]
    mov rsi, rbx
    call .Lq_path
    mov qword ptr [rsp+232], 0
    mov qword ptr [rsp+240], 0
    call .Lq_now_ns
    push 0
    push rax
    mov rdi, [rbx]
    lea rsi, [rsp+192+16]
    mov edx, 1
    lea rcx, [rsp+232+16]
    mov r8, [rsp+152+16]
    mov r9, [rsp+176+16]|} ];
  sym 9;
  ins
    [ {|    add rsp, 16
    inc qword ptr [rsp+160]
    jmp .Lq_cp_drain_loop
.Lq_cp_drive:
    mov rdi, rbx
    call .Lq_drive_timers
    xor r12d, r12d
    jmp .Lq_cp_free
.Lq_cp_io:
    mov r12, -5
.Lq_cp_free:
    mov rdi, [rsp+152]
    call free@PLT
    mov rax, r12
    jmp .Lq_cp_out
.Lq_cp_nomem:
    mov rax, -12
    jmp .Lq_cp_out
.Lq_cp_unsup:
    mov rax, -1
    jmp .Lq_cp_out
.Lq_cp_bad22:
    mov rax, -22
.Lq_cp_out:
    add rsp, 272
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* conn_handshake_completed(conn,out) *)
; {|sa_std_quic_conn_handshake_completed:
    test rsi, rsi
    jz .Lq_bad22
    push rbx
    mov rbx, rsi
    call .Lq_conn_of
    test rax, rax
    jz .Lq_hs_bad
    mov eax, [rax+352]
    mov [rbx], eax
    xor eax, eax
    pop rbx
    ret
.Lq_hs_bad:
    mov rax, -22
    pop rbx
    ret|}
(* stream_open(conn,out) *)
; {|sa_std_quic_stream_open:
    test rsi, rsi
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    sub rsp, 16
    mov rbx, rsi
    mov qword ptr [rbx], -1
    call .Lq_conn_of
    test rax, rax
    jz .Lq_so_bad22
    mov r12, rax
    call .Lqdyn_ensure
    test eax, eax
    jz .Lq_so_unsup
    mov qword ptr [rsp], -1
    mov rdi, [r12]
    lea rsi, [rsp]
    xor edx, edx|} ];
  sym 7;
  ins
    [ {|    test eax, eax
    jnz .Lq_so_io
    mov rdi, r12
    mov rsi, [rsp]
    call .Lq_raw_ensure
    test rax, rax
    jz .Lq_so_nomem
    mov rax, [rsp]
    mov [rbx], rax
    xor eax, eax
    jmp .Lq_so_out
.Lq_so_io:
    mov rax, -5
    jmp .Lq_so_out
.Lq_so_nomem:
    mov rax, -12
    jmp .Lq_so_out
.Lq_so_unsup:
    mov rax, -1
    jmp .Lq_so_out
.Lq_so_bad22:
    mov rax, -22
.Lq_so_out:
    add rsp, 16
    pop r13
    pop r12
    pop rbx
    ret|}
(* stream_write(conn,sid,data,len,fin,out_written) *)
; {|sa_std_quic_stream_write:
    test r9, r9
    jz .Lq_bad22
    mov qword ptr [r9], 0
    cmp rcx, 16777216
    ja .Lq_bad22
    test rdx, rdx
    jz .Lq_bad22
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, r9
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov [rsp], r8
    call .Lq_conn_of
    test rax, rax
    jz .Lq_sw_bad22
    mov r15, rax
    mov rdi, rax
    mov rsi, r12
    call .Lq_raw_ensure
    test rax, rax
    jz .Lq_sw_nomem
    mov [rsp+8], rax
    lea rdi, [rax+56]
    mov rsi, r13
    mov rdx, r14
    call .Lq_buf_append
    test eax, eax
    jz .Lq_sw_nomem
    cmp qword ptr [rsp], 0
    je .Lq_sw_ok
    mov rax, [rsp+8]
    mov qword ptr [rax+88], 1
.Lq_sw_ok:
    mov [rbx], r14
    xor eax, eax
    jmp .Lq_sw_out
.Lq_sw_nomem:
    mov rax, -12
    jmp .Lq_sw_out
.Lq_sw_bad22:
    mov rax, -22
.Lq_sw_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* stream_read(conn,sid,out,cap,out_read,out_fin) *)
; {|sa_std_quic_stream_read:
    test r8, r8
    jz .Lq_bad22
    mov qword ptr [r8], 0
    test r9, r9
    jz .Lq_sr_fin_ptr_ok
    mov dword ptr [r9], 0
.Lq_sr_fin_ptr_ok:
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
    call .Lq_conn_of
    test rax, rax
    jz .Lq_sr_bad22
    mov rdi, rax
    mov rsi, r12
    call .Lq_raw_get
    test rax, rax
    jz .Lq_sr_again
    mov r15, rax
    mov rax, [r15+16]
    sub rax, [r15+32]
    cmp rax, r14
    jbe .Lq_sr_n_set
    mov rax, r14
.Lq_sr_n_set:
    mov [rsp+8], rax|}
(* fin = recv_fin && recv_off+n >= recv.len *)
; {|    mov qword ptr [rsp+16], 0
    cmp qword ptr [r15+40], 0
    je .Lq_sr_code
    mov rcx, [r15+32]
    add rcx, rax
    cmp rcx, [r15+16]
    jb .Lq_sr_code
    mov qword ptr [rsp+16], 1
.Lq_sr_code:
    mov qword ptr [rsp+24], 0
    cmp qword ptr [rsp+8], 0
    jne .Lq_sr_copy
    cmp qword ptr [r15+40], 0
    jne .Lq_sr_copy
    mov qword ptr [rsp+24], -11
.Lq_sr_copy:
    cmp qword ptr [rsp+8], 0
    je .Lq_sr_consume
    test r13, r13
    jz .Lq_sr_bad22
    mov rdi, r13
    mov rsi, [r15+8]
    add rsi, [r15+32]
    mov rdx, [rsp+8]
    call memcpy@PLT
.Lq_sr_consume:
    mov rax, [rsp+8]
    add [r15+32], rax
    mov rcx, [r15+32]
    cmp rcx, [r15+16]
    jb .Lq_sr_store
    mov qword ptr [r15+16], 0
    mov qword ptr [r15+32], 0
.Lq_sr_store:
    mov rax, [rsp+8]
    mov [rbx], rax
    cmp qword ptr [rsp], 0
    je .Lq_sr_ret
    mov rax, [rsp]
    mov ecx, [rsp+16]
    mov [rax], ecx
.Lq_sr_ret:
    mov rax, [rsp+24]
    jmp .Lq_sr_out
.Lq_sr_again:
    mov rax, -11
    jmp .Lq_sr_out
.Lq_sr_bad22:
    mov rax, -22
.Lq_sr_out:
    add rsp, 32
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ]

let emit_quic_dynamic e =
  let esc s = String.escaped s in
  List.iter e
    [ {|# ---- U5 quic loader + U6a raw machine (dynamic dlopen) ----|}
(* .Lqdyn_append: rdi=dst_base rsi=len_ptr rdx=cstr rcx=cap
         appends cstr at dst+len, updates len, NUL-terminates *)
; {|.Lqdyn_append:
    mov rax, [rsi]
    xor r8d, r8d
.Lqdyn_append_loop:
    mov r9b, [rdx+r8]
    test r9b, r9b
    jz .Lqdyn_append_done
    lea r10, [rax+1]
    cmp r10, rcx
    jae .Lqdyn_append_done
    mov [rdi+rax], r9b
    inc rax
    inc r8
    jmp .Lqdyn_append_loop
.Lqdyn_append_done:
    mov byte ptr [rdi+rax], 0
    mov [rsi], rax
    ret|}
(* .Lqdyn_reason: rdi=cstr, append to reason if room *)
; {|.Lqdyn_reason:
    lea rax, [rip + sa_quic_state]
    lea rsi, [rax+80]
    lea rax, [rax+128]
    mov rdx, rdi
    mov rdi, rax
    mov ecx, 512
    jmp .Lqdyn_append|}
(* .Lqdyn_ensure -> eax ready_all 0/1
         frame: 5 pushes + sub 1040 (rsp%16=0 at calls);
         path at [rsp..1023], [rsp+1024]=env [rsp+1032]=lib idx *)
; {|.Lqdyn_ensure:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 1040
    lea rdi, [rip + .Lqdyn_env_name]
    call getenv@PLT
    test rax, rax
    jnz .Lqdyn_env_have
    lea rax, [rip + .Lqdyn_empty]
.Lqdyn_env_have:
    mov [rsp+1024], rax
    lea r12, [rip + sa_quic_state]
    mov rdi, [r12+72]
    test rdi, rdi
    jz .Lqdyn_reload
    mov rsi, rax
    call .Lsa_dl_streq
    test eax, eax
    jz .Lqdyn_reload
    mov rax, [r12+64]
    jmp .Lqdyn_out
.Lqdyn_reload:
    mov rdi, [r12+72]
    test rdi, rdi
    jz .Lqdyn_env_cleared
    call free@PLT
.Lqdyn_env_cleared:
    mov qword ptr [r12+72], 0|}
(* copy env key (cap 900; longer keys never match a real dir) *)
; {|    mov rbx, [rsp+1024]
    xor ecx, ecx
.Lqdyn_env_len:
    cmp byte ptr [rbx+rcx], 0
    je .Lqdyn_env_dup
    inc rcx
    cmp rcx, 900
    jb .Lqdyn_env_len
.Lqdyn_env_dup:
    mov r13, rcx
    lea rdi, [rcx+1]
    call malloc@PLT
    test rax, rax
    jz .Lqdyn_env_nocopy
    mov [r12+72], rax
    mov rdi, rax
    mov rsi, rbx
    mov rcx, r13
    cld
    rep movsb
    mov byte ptr [rdi], 0
.Lqdyn_env_nocopy:|}
(* clear previous probe *)
; {|    xor r13d, r13d
.Lqdyn_clear_loop:
    cmp r13, 4
    jae .Lqdyn_cleared
    mov rdi, [r12+r13*8]
    test rdi, rdi
    jz .Lqdyn_clear_next
    call dlclose@PLT
.Lqdyn_clear_next:
    mov qword ptr [r12+r13*8], 0
    mov qword ptr [r12+32+r13*8], 0
    inc r13
    jmp .Lqdyn_clear_loop
.Lqdyn_cleared:
    mov qword ptr [r12+64], 0
    mov qword ptr [r12+80], 0
    mov byte ptr [r12+128], 0
    lea rdi, [rip + sa_quic_syms]
    xor eax, eax
    mov ecx, 61
    cld
    rep stosq
    mov qword ptr [rsp+1032], 0
.Lqdyn_lib_loop:
    mov r13, [rsp+1032]
    cmp r13, 4
    jae .Lqdyn_finish
    lea rax, [rip + .Lqdyn_lib_table]
    shl r13, 5
    lea r14, [rax+r13]
    mov r13, [rsp+1032]|}
(* build target path *)
; {|    mov rbx, [rsp+1024]
    cmp byte ptr [rbx], 0
    je .Lqdyn_target_soname
    lea rdi, [rsp]
    xor ecx, ecx
.Lqdyn_path_env:
    mov al, [rbx+rcx]
    test al, al
    jz .Lqdyn_path_slash
    cmp rcx, 990
    jae .Lqdyn_lib_missing
    mov [rsp+rcx], al
    inc rcx
    jmp .Lqdyn_path_env
.Lqdyn_path_slash:
    mov byte ptr [rsp+rcx], 47
    inc rcx
    mov rsi, [r14]
    xor edx, edx
.Lqdyn_path_soname:
    mov al, [rsi+rdx]
    mov [rsp+rcx], al
    test al, al
    jz .Lqdyn_target_path
    inc rcx
    inc rdx
    cmp rcx, 1020
    jb .Lqdyn_path_soname
    jmp .Lqdyn_lib_missing
.Lqdyn_target_path:
    lea rdi, [rsp]
    jmp .Lqdyn_dlopen
.Lqdyn_target_soname:
    mov rdi, [r14]
.Lqdyn_dlopen:
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jz .Lqdyn_lib_missing
    mov r15, rax|}
(* resolve symbols [r14+16]=first idx [r14+24]=count *)
; {|    mov rbx, [r14+16]
    mov rcx, [r14+24]
    lea rcx, [rbx+rcx]
.Lqdyn_sym_loop:
    cmp rbx, rcx
    jae .Lqdyn_lib_ok
    push rcx
    sub rsp, 8
    lea rax, [rip + .Lqdyn_sym_table]
    mov rsi, [rax+rbx*8]
    mov rdi, r15
    call dlsym@PLT
    add rsp, 8
    pop rcx
    lea rdx, [rip + sa_quic_syms]
    mov [rdx+rbx*8], rax
    test rax, rax
    jz .Lqdyn_sym_missing
    inc rbx
    jmp .Lqdyn_sym_loop
.Lqdyn_sym_missing:
    cmp qword ptr [r12+80], 0
    jne .Lqdyn_sym_bad_close
    mov rdi, [r14]
    call .Lqdyn_reason
    lea rdi, [rip + .Lqdyn_reason_midsym]
    call .Lqdyn_reason
    lea rax, [rip + .Lqdyn_sym_table]
    mov rdi, [rax+rbx*8]
    call .Lqdyn_reason
    lea rdi, [rip + .Lqdyn_reason_apt]
    call .Lqdyn_reason
    mov rdi, [r14+8]
    call .Lqdyn_reason
    lea rdi, [rip + .Lqdyn_reason_rparen]
    call .Lqdyn_reason
.Lqdyn_sym_bad_close:
    mov rdi, r15
    call dlclose@PLT
    mov rbx, [r14+16]
    mov rcx, [r14+24]
    lea rcx, [rbx+rcx]
    lea rdx, [rip + sa_quic_syms]
.Lqdyn_sym_clear:
    cmp rbx, rcx
    jae .Lqdyn_lib_next
    mov qword ptr [rdx+rbx*8], 0
    inc rbx
    jmp .Lqdyn_sym_clear
.Lqdyn_lib_ok:
    mov rax, [rsp+1032]
    mov [r12+rax*8], r15
    mov qword ptr [r12+32+rax*8], 1
    jmp .Lqdyn_lib_next
.Lqdyn_lib_missing:
    cmp qword ptr [r12+80], 0
    jne .Lqdyn_lib_next
    lea rdi, [rip + .Lqdyn_reason_missing]
    call .Lqdyn_reason
    mov rdi, [r14]
    call .Lqdyn_reason
    lea rdi, [rip + .Lqdyn_reason_apt]
    call .Lqdyn_reason
    mov rdi, [r14+8]
    call .Lqdyn_reason
    lea rdi, [rip + .Lqdyn_reason_rparen]
    call .Lqdyn_reason
.Lqdyn_lib_next:
    inc qword ptr [rsp+1032]
    jmp .Lqdyn_lib_loop
.Lqdyn_finish:
    mov rax, [r12+32]
    and rax, [r12+40]
    and rax, [r12+48]
    and rax, [r12+56]
    mov [r12+64], rax
    test rax, rax
    jz .Lqdyn_done
    mov qword ptr [r12+80], 0
    mov byte ptr [r12+128], 0
    lea rdi, [rip + .Lqdyn_reason_ready]
    call .Lqdyn_reason
.Lqdyn_done:
    mov rax, [r12+64]
.Lqdyn_out:
    add rsp, 1040
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* supported stays 0 until HTTP/3 lands (U6b); raw QUIC
         alone does not flip it *)
; {|sa_std_quic_supported:
sa_std_http3_supported:
    test rdi, rdi
    jz .Lqdyn_bad22
    push rbx
    mov rbx, rdi
    call .Lqdyn_ensure
    lea rax, [rip + sa_quic_state]
    mov eax, [rax+64]
    mov [rbx], eax
    xor eax, eax
    pop rbx
    ret
.Lqdyn_bad22:
    mov rax, -22
    ret|}
(* caps: build JSON into state+640, hand to .Lpf_make_json *)
; {|sa_std_quic_capabilities_json:
    test rdi, rdi
    jz .Lqdyn_bad22
    push rbx
    push r12
    push r13
    sub rsp, 16
    mov rbx, rdi
    call .Lqdyn_ensure
    lea r12, [rip + sa_quic_state]
    mov qword ptr [rsp], 0
    lea r13, [r12+640]
    mov byte ptr [r13], 0
    lea rdx, [rip + .Lqdyn_caps_head]
    call .Lqdyn_caps_append
    mov rax, [r12+64]
    call .Lqdyn_caps_bool
    lea rdx, [rip + .Lqdyn_caps_ngtcp2]
    call .Lqdyn_caps_append
    mov rax, [r12+32]
    and rax, [r12+40]
    call .Lqdyn_caps_bool
    lea rdx, [rip + .Lqdyn_caps_nghttp3]
    call .Lqdyn_caps_append
    mov rax, [r12+56]
    call .Lqdyn_caps_bool
    lea rdx, [rip + .Lqdyn_caps_gnutls]
    call .Lqdyn_caps_append
    mov rax, [r12+48]
    call .Lqdyn_caps_bool
    lea rdx, [rip + .Lqdyn_caps_tail]
    call .Lqdyn_caps_append
    mov rax, [r12+64]
    call .Lqdyn_caps_bool
    lea rdx, [rip + .Lqdyn_caps_reason]
    call .Lqdyn_caps_append
    lea rdx, [r12+128]
    call .Lqdyn_caps_append
    lea rdx, [rip + .Lqdyn_caps_end]
    call .Lqdyn_caps_append
    mov rdi, rbx
    mov esi, 1128879441
    mov rdx, r13
    mov rcx, [rsp]
    add rsp, 16
    pop r13
    pop r12
    pop rbx
    jmp .Lpf_make_json|}
(* caps append: rdx=cstr, uses r13=dst, [rsp+8]=len in caller
         frame (return addr at [rsp]) *)
; {|.Lqdyn_caps_append:
    mov rdi, r13
    lea rsi, [rsp+8]
    mov ecx, 1024
    jmp .Lqdyn_append
.Lqdyn_caps_bool:
    test rax, rax
    jz .Lqdyn_caps_false
    lea rdx, [rip + .Lqdyn_true]
    jmp .Lqdyn_caps_append
.Lqdyn_caps_false:
    lea rdx, [rip + .Lqdyn_false]
    jmp .Lqdyn_caps_append
.Lqdyn_env_name: .asciz "SA_QUIC_LIB_DIR"
.Lqdyn_empty: .asciz ""
.Lqdyn_reason_missing: .asciz "missing "
.Lqdyn_reason_midsym: .asciz " missing symbol "
.Lqdyn_reason_apt: .asciz " (apt install "
.Lqdyn_reason_rparen: .asciz ")"
.Lqdyn_reason_ready: .asciz "ngtcp2 + GnuTLS crypto backend + nghttp3 are available"
.Lqdyn_caps_head: .asciz "{\"module\":\"quic\",\"supported\":"
.Lqdyn_caps_ngtcp2: .asciz ",\"ngtcp2\":"
.Lqdyn_caps_nghttp3: .asciz ",\"nghttp3\":"
.Lqdyn_caps_gnutls: .asciz ",\"gnutls\":"
.Lqdyn_caps_tail: .asciz ",\"openssl\":false,\"alpn\":[\"h3\"],\"protocolMachine\":"
.Lqdyn_caps_reason: .asciz ",\"reason\":\""
.Lqdyn_caps_end: .asciz "\"}"
.Lqdyn_true: .asciz "true"
.Lqdyn_false: .asciz "false"|} ];
  emit_quic_machine e;
  Quic_h3_asm.emit e;
  (* string + pointer tables *)
  let sym_index = ref 0 in
  List.iteri
    (fun li (soname, apt, syms) ->
      e (Printf.sprintf ".Lqdyn_lib%d_name: .asciz \"%s\"" li (esc soname));
      e (Printf.sprintf ".Lqdyn_lib%d_apt: .asciz \"%s\"" li (esc apt));
      List.iter
        (fun s ->
          e (Printf.sprintf ".Lqdyn_sym%d: .asciz \"%s\"" !sym_index (esc s));
          incr sym_index)
        syms)
    quic_libs;
  e "    .section .data.rel.ro";
  e "    .p2align 3";
  e ".Lqdyn_lib_table:";
  let first = ref 0 in
  List.iteri
    (fun li (_, _, syms) ->
      e (Printf.sprintf "    .quad .Lqdyn_lib%d_name, .Lqdyn_lib%d_apt, %d, %d"
           li li !first (List.length syms));
      first := !first + List.length syms)
    quic_libs;
  e ".Lqdyn_sym_table:";
  for i = 0 to !sym_index - 1 do
    e (Printf.sprintf "    .quad .Lqdyn_sym%d" i)
  done;
  e "    .text"

(* U4a+U4b tree-sitter batches A+B (34 surfaces) for --link=dynamic ASM.
   Mirrors lib/ts_stubs.c: dlopen core (SA_TREE_SITTER_DIR
   authoritative when set, else libtree-sitter.so then .so.0),
   all 33 symbols all-or-nothing (language_version falls back to
   language_abi_version), grammar cache by name, reload on env
   change only with no live handles, shared handle counter from 1,
   per-type registries, tree owns source copy.  Batch B adds
   query/cursor registries, match capture and incremental parse.
   State sa_ts_state: +0 core +8 loaded_env +16 ready +24 core_dir
   +32 next_handle +40 parsers +48 trees +56 nodes +64 queries
   +72 cursors +80 grammars +88 fn table 33*8 +352 tried. *)

let ts_symbols =
  [ "ts_parser_new"; "ts_parser_delete"; "ts_parser_set_language";
    "ts_language_version"; "ts_parser_parse_string"; "ts_tree_delete";
    "ts_tree_root_node"; "ts_node_string"; "ts_node_type";
    "ts_node_is_null"; "ts_node_child_count";
    "ts_node_named_child_count"; "ts_node_child"; "ts_node_named_child";
    "ts_node_child_by_field_name"; "ts_node_start_byte";
    "ts_node_end_byte"; "ts_node_parent"; "ts_node_is_named";
    "ts_node_is_missing"; "ts_node_has_error"; "ts_node_start_point";
    "ts_node_end_point"; "ts_query_new"; "ts_query_delete";
    "ts_query_pattern_count"; "ts_query_capture_count";
    "ts_query_capture_name_for_id"; "ts_query_cursor_new";
    "ts_query_cursor_delete"; "ts_query_cursor_exec";
    "ts_query_cursor_next_match"; "ts_tree_edit" ]

let emit_ts_dynamic e =
  let fn idx =
    e (Printf.sprintf
         "    lea rax, [rip + sa_ts_state]\n    call qword ptr [rax+%d]"
         (88 + idx * 8))
  in
  List.iter e
    [ {|# ---- U4a+U4b tree-sitter batches A+B (dynamic dlopen) ----
.Ltsdyn_lang_ok:
    xor ecx, ecx
.Ltsdyn_lang_loop:
    cmp rcx, rsi
    jae .Ltsdyn_lang_good
    movzx eax, byte ptr [rdi+rcx]
    cmp eax, 95
    je .Ltsdyn_lang_next
    cmp eax, 97
    jb .Ltsdyn_lang_digit
    cmp eax, 122
    jbe .Ltsdyn_lang_next
    jmp .Ltsdyn_lang_bad
.Ltsdyn_lang_digit:
    cmp eax, 48
    jb .Ltsdyn_lang_bad
    cmp eax, 57
    ja .Ltsdyn_lang_bad
.Ltsdyn_lang_next:
    inc rcx
    jmp .Ltsdyn_lang_loop
.Ltsdyn_lang_good:
    xor eax, eax
    ret
.Ltsdyn_lang_bad:
    mov eax, 1
    ret|}
(* strlen rdi -> rax *)
; {|.Ltsdyn_strlen:
    xor eax, eax
.Ltsdyn_strlen_loop:
    cmp byte ptr [rdi+rax], 0
    je .Ltsdyn_strlen_done
    inc rax
    jmp .Ltsdyn_strlen_loop
.Ltsdyn_strlen_done:
    ret|}
(* dup_len rdi=ptr rsi=len -> rax malloc cstr or 0 (cap 16MiB) *)
; {|.Ltsdyn_dup_len:
    cmp rsi, 16777216
    ja .Ltsdyn_dup_fail
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    lea rdi, [rsi+1]
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_dup_out
    mov r13, rax
    mov rdi, rax
    mov rsi, rbx
    mov rcx, r12
    cld
    rep movsb
    mov byte ptr [r13+r12], 0
    mov rax, r13
.Ltsdyn_dup_out:
    pop r13
    pop r12
    pop rbx
    ret
.Ltsdyn_dup_fail:
    xor eax, eax
    ret|}
(* find: rdi=handle esi=list state offset edx=next offset
         -> rax entry or 0 (no calls) *)
; {|.Ltsdyn_find:
    lea rax, [rip + sa_ts_state]
    mov rax, [rax+rsi]
.Ltsdyn_find_loop:
    test rax, rax
    jz .Ltsdyn_find_done
    cmp [rax], rdi
    je .Ltsdyn_find_done
    mov rax, [rax+rdx]
    jmp .Ltsdyn_find_loop
.Ltsdyn_find_done:
    ret|}
(* unlink: same args -> rax entry removed or 0 *)
; {|.Ltsdyn_unlink:
    lea rcx, [rip + sa_ts_state]
    lea rcx, [rcx+rsi]
.Ltsdyn_unlink_loop:
    mov rax, [rcx]
    test rax, rax
    jz .Ltsdyn_unlink_done
    cmp [rax], rdi
    je .Ltsdyn_unlink_hit
    lea rcx, [rax+rdx]
    jmp .Ltsdyn_unlink_loop
.Ltsdyn_unlink_hit:
    mov r8, [rax+rdx]
    mov [rcx], r8
.Ltsdyn_unlink_done:
    ret|}
(* next_handle -> rax (shared counter from 1) *)
; {|.Ltsdyn_next_handle:
    lea rax, [rip + sa_ts_state]
    mov rcx, [rax+32]
    test rcx, rcx
    jnz .Ltsdyn_next_have
    mov ecx, 1
.Ltsdyn_next_have:
    lea rdx, [rcx+1]
    mov [rax+32], rdx
    mov rax, rcx
    ret|}
(* copyout: rdi=text rsi=len rdx=buf rcx=cap r8=out_len
         -> eax status; out_len null is 1 with no write *)
; {|.Ltsdyn_copyout:
    test r8, r8
    jz .Ltsdyn_copyout_inv
    mov [r8], rsi
    cmp rsi, rcx
    ja .Ltsdyn_copyout_trunc
    test rsi, rsi
    jz .Ltsdyn_copyout_ok
    test rdx, rdx
    jz .Ltsdyn_copyout_inv
    mov rcx, rsi
    mov rsi, rdi
    mov rdi, rdx
    cld
    rep movsb
.Ltsdyn_copyout_ok:
    xor eax, eax
    ret
.Ltsdyn_copyout_trunc:
    mov eax, 9
    ret
.Ltsdyn_copyout_inv:
    mov eax, 1
    ret|}
(* register_node: rdi=&TSNode rsi=tree_handle -> rax handle|0 *)
; {|.Ltsdyn_register_node:
    push rbx
    push r12
    push r13
    mov rbx, rdi
    mov r12, rsi
    mov edi, 56
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_reg_out
    mov r13, rax
    lea rdi, [rax+8]
    mov rsi, rbx
    mov ecx, 32
    cld
    rep movsb
    mov [r13+40], r12
    call .Ltsdyn_next_handle
    mov [r13], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+56]
    mov [r13+48], rdx
    mov [rcx+56], r13
.Ltsdyn_reg_out:
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* ensure: frame 5 pushes + sub 4112; path [rsp..4095],
     [rsp+4096]=env [rsp+4104]=handle *)
  List.iter e
    [ {|.Ltsdyn_ensure:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 4112
    lea r12, [rip + sa_ts_state]
    lea rdi, [rip + .Ltsdyn_env_name]
    call getenv@PLT
    test rax, rax
    jnz .Ltsdyn_env_have
    lea rax, [rip + .Ltsdyn_empty]
.Ltsdyn_env_have:
    mov [rsp+4096], rax
    cmp qword ptr [r12+352], 0
    je .Ltsdyn_load
    mov rdi, [r12+8]
    test rdi, rdi
    jz .Ltsdyn_live_check
    mov rsi, rax
    call .Lsa_dl_streq
    test eax, eax
    jz .Ltsdyn_live_check
    mov rax, [r12+16]
    jmp .Ltsdyn_ensure_out
.Ltsdyn_live_check:
    cmp qword ptr [r12+40], 0
    jne .Ltsdyn_keep_old
    cmp qword ptr [r12+48], 0
    jne .Ltsdyn_keep_old
    cmp qword ptr [r12+56], 0
    jne .Ltsdyn_keep_old
    cmp qword ptr [r12+64], 0
    jne .Ltsdyn_keep_old
    cmp qword ptr [r12+72], 0
    jne .Ltsdyn_keep_old
    jmp .Ltsdyn_unload
.Ltsdyn_keep_old:
    mov rax, [r12+16]
    jmp .Ltsdyn_ensure_out
.Ltsdyn_unload:|}
(* drop grammars *)
; {|.Ltsdyn_drop_grammar:
    mov rbx, [r12+80]
    test rbx, rbx
    jz .Ltsdyn_grammars_dropped
    mov rax, [rbx+24]
    mov [r12+80], rax
    mov rdi, [rbx+8]
    test rdi, rdi
    jz .Ltsdyn_drop_name
    call dlclose@PLT
.Ltsdyn_drop_name:
    mov rdi, [rbx]
    call free@PLT
    mov rdi, rbx
    call free@PLT
    jmp .Ltsdyn_drop_grammar
.Ltsdyn_grammars_dropped:
    mov rdi, [r12]
    test rdi, rdi
    jz .Ltsdyn_core_closed
    call dlclose@PLT
.Ltsdyn_core_closed:
    mov qword ptr [r12], 0
    mov qword ptr [r12+16], 0
    mov rdi, [r12+24]
    call free@PLT
    mov qword ptr [r12+24], 0
    lea rdi, [r12+88]
    xor eax, eax
    mov ecx, 33
    cld
    rep stosq
.Ltsdyn_load:
    mov qword ptr [r12+352], 1
    mov rdi, [r12+8]
    call free@PLT
    mov qword ptr [r12+8], 0
    mov rbx, [rsp+4096]
    mov rdi, rbx
    call .Ltsdyn_strlen
    mov rdi, rbx
    mov rsi, rax
    call .Ltsdyn_dup_len
    mov [r12+8], rax
    test rax, rax
    jz .Ltsdyn_not_ready
    mov qword ptr [rsp+4104], 0
    cmp byte ptr [rbx], 0
    je .Ltsdyn_try_system|}
(* path = env + /libtree-sitter.so into [rsp] cap 4096 *)
; {|    lea rdi, [rsp]
    xor ecx, ecx
.Ltsdyn_path_env:
    mov al, [rbx+rcx]
    test al, al
    jz .Ltsdyn_path_suffix
    cmp rcx, 4050
    jae .Ltsdyn_not_ready
    mov [rsp+rcx], al
    inc rcx
    jmp .Ltsdyn_path_env
.Ltsdyn_path_suffix:
    lea rsi, [rip + .Ltsdyn_core_suffix]
    xor edx, edx
.Ltsdyn_path_suffix_loop:
    mov al, [rsi+rdx]
    mov [rsp+rcx], al
    test al, al
    jz .Ltsdyn_path_done
    inc rcx
    inc rdx
    jmp .Ltsdyn_path_suffix_loop
.Ltsdyn_path_done:
    lea rdi, [rsp]
    mov esi, 2
    call dlopen@PLT
    mov [rsp+4104], rax
    test rax, rax
    jz .Ltsdyn_not_ready
    mov rdi, rbx
    call .Ltsdyn_strlen
    mov rdi, rbx
    mov rsi, rax
    call .Ltsdyn_dup_len
    mov [r12+24], rax
    jmp .Ltsdyn_resolve
.Ltsdyn_try_system:
    lea rdi, [rip + .Ltsdyn_core_name]
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jnz .Ltsdyn_system_have
    lea rdi, [rip + .Ltsdyn_core_soname]
    mov esi, 2
    call dlopen@PLT
    test rax, rax
    jz .Ltsdyn_not_ready
.Ltsdyn_system_have:
    mov [rsp+4104], rax
.Ltsdyn_resolve:
    xor r13d, r13d
.Ltsdyn_sym_loop:
    cmp r13, 33
    jae .Ltsdyn_resolved
    lea rax, [rip + .Ltsdyn_sym_table]
    mov rsi, [rax+r13*8]
    mov rdi, [rsp+4104]
    call dlsym@PLT
    test rax, rax
    jnz .Ltsdyn_sym_store
    cmp r13, 3
    jne .Ltsdyn_missing_symbol
    lea rsi, [rip + .Ltsdyn_abi_name]
    mov rdi, [rsp+4104]
    call dlsym@PLT
    test rax, rax
    jz .Ltsdyn_missing_symbol
.Ltsdyn_sym_store:
    mov [r12+88+r13*8], rax
    inc r13
    jmp .Ltsdyn_sym_loop
.Ltsdyn_missing_symbol:
    mov rdi, [rsp+4104]
    call dlclose@PLT
    mov rdi, [r12+24]
    call free@PLT
    mov qword ptr [r12+24], 0
    lea rdi, [r12+88]
    xor eax, eax
    mov ecx, 33
    cld
    rep stosq
    jmp .Ltsdyn_not_ready
.Ltsdyn_resolved:
    mov rax, [rsp+4104]
    mov [r12], rax
    mov qword ptr [r12+16], 1
    mov eax, 1
    jmp .Ltsdyn_ensure_out
.Ltsdyn_not_ready:
    xor eax, eax
.Ltsdyn_ensure_out:
    add rsp, 4112
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* load_language: rdi=name ptr rsi=len (validated) -> rax lang|0
     frame 5 pushes + sub 4112; name cstr [rsp+4096..4160] is past
     path buffer, so path [rsp..4031], name at [rsp+4032] *)
  List.iter e
    [ {|.Ltsdyn_load_language:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 4112
    lea r12, [rip + sa_ts_state]
    lea rbx, [rsp+4032]
    xor ecx, ecx
.Ltsdyn_ll_name_copy:
    cmp rcx, rsi
    jae .Ltsdyn_ll_name_done
    mov al, [rdi+rcx]
    mov [rbx+rcx], al
    inc rcx
    jmp .Ltsdyn_ll_name_copy
.Ltsdyn_ll_name_done:
    mov byte ptr [rbx+rcx], 0
    mov r13, [r12+80]
.Ltsdyn_ll_cache_loop:
    test r13, r13
    jz .Ltsdyn_ll_load
    mov rdi, [r13]
    mov rsi, rbx
    call .Lsa_dl_streq
    test eax, eax
    jnz .Ltsdyn_ll_cached
    mov r13, [r13+24]
    jmp .Ltsdyn_ll_cache_loop
.Ltsdyn_ll_cached:
    mov rax, [r13+16]
    jmp .Ltsdyn_ll_out
.Ltsdyn_ll_load:
    mov qword ptr [rsp+4096], 0
    cmp qword ptr [r12+24], 0
    je .Ltsdyn_ll_bare|}
(* path core_dir + /libtree-sitter- + name + .so *)
; {|    mov r14, [r12+24]
    xor ecx, ecx
.Ltsdyn_ll_dir_copy:
    mov al, [r14+rcx]
    test al, al
    jz .Ltsdyn_ll_mid
    cmp rcx, 3950
    jae .Ltsdyn_ll_bare
    mov [rsp+rcx], al
    inc rcx
    jmp .Ltsdyn_ll_dir_copy
.Ltsdyn_ll_mid:
    lea rsi, [rip + .Ltsdyn_grammar_mid]
    xor edx, edx
.Ltsdyn_ll_mid_loop:
    mov al, [rsi+rdx]
    test al, al
    jz .Ltsdyn_ll_name_path
    mov [rsp+rcx], al
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_mid_loop
.Ltsdyn_ll_name_path:
    xor edx, edx
.Ltsdyn_ll_name_path_loop:
    mov al, [rbx+rdx]
    test al, al
    jz .Ltsdyn_ll_ext
    mov [rsp+rcx], al
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_name_path_loop
.Ltsdyn_ll_ext:
    lea rsi, [rip + .Ltsdyn_so_ext]
    xor edx, edx
.Ltsdyn_ll_ext_loop:
    mov al, [rsi+rdx]
    mov [rsp+rcx], al
    test al, al
    jz .Ltsdyn_ll_dlopen_dir
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_ext_loop
.Ltsdyn_ll_dlopen_dir:
    lea rdi, [rsp]
    mov esi, 2
    call dlopen@PLT
    mov [rsp+4096], rax
    test rax, rax
    jnz .Ltsdyn_ll_symbol
.Ltsdyn_ll_bare:
    lea rsi, [rip + .Ltsdyn_grammar_bare]
    xor ecx, ecx
.Ltsdyn_ll_bare_loop:
    mov al, [rsi+rcx]
    test al, al
    jz .Ltsdyn_ll_bare_name
    mov [rsp+rcx], al
    inc rcx
    jmp .Ltsdyn_ll_bare_loop
.Ltsdyn_ll_bare_name:
    xor edx, edx
.Ltsdyn_ll_bare_name_loop:
    mov al, [rbx+rdx]
    test al, al
    jz .Ltsdyn_ll_bare_ext
    mov [rsp+rcx], al
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_bare_name_loop
.Ltsdyn_ll_bare_ext:
    lea rsi, [rip + .Ltsdyn_so_ext]
    xor edx, edx
.Ltsdyn_ll_bare_ext_loop:
    mov al, [rsi+rdx]
    mov [rsp+rcx], al
    test al, al
    jz .Ltsdyn_ll_dlopen_bare
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_bare_ext_loop
.Ltsdyn_ll_dlopen_bare:
    lea rdi, [rsp]
    mov esi, 2
    call dlopen@PLT
    mov [rsp+4096], rax
    test rax, rax
    jz .Ltsdyn_ll_fail
.Ltsdyn_ll_symbol:
    lea rsi, [rip + .Ltsdyn_lang_prefix]
    xor ecx, ecx
.Ltsdyn_ll_sym_loop:
    mov al, [rsi+rcx]
    test al, al
    jz .Ltsdyn_ll_sym_name
    mov [rsp+rcx], al
    inc rcx
    jmp .Ltsdyn_ll_sym_loop
.Ltsdyn_ll_sym_name:
    xor edx, edx
.Ltsdyn_ll_sym_name_loop:
    mov al, [rbx+rdx]
    mov [rsp+rcx], al
    test al, al
    jz .Ltsdyn_ll_dlsym
    inc rcx
    inc rdx
    jmp .Ltsdyn_ll_sym_name_loop
.Ltsdyn_ll_dlsym:
    mov rdi, [rsp+4096]
    lea rsi, [rsp]
    call dlsym@PLT
    test rax, rax
    jz .Ltsdyn_ll_fail_close
    call rax
    test rax, rax
    jz .Ltsdyn_ll_fail_close
    mov r14, rax
    mov edi, 32
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_ll_fail_close
    mov r13, rax
    mov rdi, rbx
    call .Ltsdyn_strlen
    mov rdi, rbx
    mov rsi, rax
    call .Ltsdyn_dup_len
    test rax, rax
    jz .Ltsdyn_ll_fail_entry
    mov [r13], rax
    mov rax, [rsp+4096]
    mov [r13+8], rax
    mov [r13+16], r14
    mov rax, [r12+80]
    mov [r13+24], rax
    mov [r12+80], r13
    mov rax, r14
    jmp .Ltsdyn_ll_out
.Ltsdyn_ll_fail_entry:
    mov rdi, r13
    call free@PLT
.Ltsdyn_ll_fail_close:
    mov rdi, [rsp+4096]
    call dlclose@PLT
.Ltsdyn_ll_fail:
    xor eax, eax
.Ltsdyn_ll_out:
    add rsp, 4112
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  ignore fn;
  (* entry points batch A *)
  List.iter e
    [ {|sa_ts_available:
    sub rsp, 8
    call .Ltsdyn_ensure
    add rsp, 8
    ret
sa_ts_parser_new:
    test rdi, rdi
    jz .Ltsdyn_inv
    mov qword ptr [rdi], 0
    push rbx
    push r12
    push r13
    mov rbx, rdi
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_pn_unsup
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+88]
    test rax, rax
    jz .Ltsdyn_pn_io
    mov r12, rax
    mov edi, 24
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_pn_nomem
    mov r13, rax
    mov [r13+8], r12
    call .Ltsdyn_next_handle
    mov [r13], rax
    mov [rbx], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+40]
    mov [r13+16], rdx
    mov [rcx+40], r13
    xor eax, eax
    jmp .Ltsdyn_pn_out
.Ltsdyn_pn_nomem:
    mov rdi, r12
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+96]
    mov eax, 5
    jmp .Ltsdyn_pn_out
.Ltsdyn_pn_io:
    mov eax, 6
    jmp .Ltsdyn_pn_out
.Ltsdyn_pn_unsup:
    mov eax, 8
.Ltsdyn_pn_out:
    pop r13
    pop r12
    pop rbx
    ret
.Ltsdyn_inv:
    mov eax, 1
    ret
.Ltsdyn_handle:
    mov eax, 2
    ret
sa_ts_parser_free:
    push rbx
    push r12
    push r13
    mov esi, 40
    mov edx, 16
    call .Ltsdyn_unlink
    test rax, rax
    jz .Ltsdyn_pf_handle
    mov rbx, rax
    mov rdi, [rbx+8]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+96]
    mov rdi, rbx
    call free@PLT
    xor eax, eax
    jmp .Ltsdyn_pf_out
.Ltsdyn_pf_handle:
    mov eax, 2
.Ltsdyn_pf_out:
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_parser_set_language:
    test rsi, rsi
    jz .Ltsdyn_inv
    test rdx, rdx
    jz .Ltsdyn_inv
    cmp rdx, 64
    ja .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov rdi, rsi
    mov rsi, rdx
    call .Ltsdyn_lang_ok
    test eax, eax
    jnz .Ltsdyn_sl_inv
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_sl_unsup
    mov rdi, rbx
    mov esi, 40
    mov edx, 16
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_sl_handle
    mov r14, rax
    mov rdi, r12
    mov rsi, r13
    call .Ltsdyn_load_language
    test rax, rax
    jz .Ltsdyn_sl_notfound
    mov r15, rax
    mov rdi, rax
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+112]
    cmp eax, 13
    jb .Ltsdyn_sl_unsup
    cmp eax, 15
    ja .Ltsdyn_sl_unsup
    mov rdi, [r14+8]
    mov rsi, r15
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+104]
    test eax, eax
    jz .Ltsdyn_sl_unsup
    xor eax, eax
    jmp .Ltsdyn_sl_out
.Ltsdyn_sl_inv:
    mov eax, 1
    jmp .Ltsdyn_sl_out
.Ltsdyn_sl_handle:
    mov eax, 2
    jmp .Ltsdyn_sl_out
.Ltsdyn_sl_notfound:
    mov eax, 3
    jmp .Ltsdyn_sl_out
.Ltsdyn_sl_unsup:
    mov eax, 8
.Ltsdyn_sl_out:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_parse:
    test rcx, rcx
    jz .Ltsdyn_inv
    mov qword ptr [rcx], 0
    test rsi, rsi
    jz .Ltsdyn_inv
    mov rax, 4294967295
    cmp rdx, rax
    ja .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, rdi
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_parse_unsup
    mov rdi, rbx
    mov esi, 40
    mov edx, 16
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_parse_handle
    mov rdi, [rax+8]
    xor esi, esi
    mov rdx, r12
    mov ecx, r13d
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+120]
    test rax, rax
    jz .Ltsdyn_parse_inv
    mov r15, rax
    mov edi, 40
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_parse_nomem
    mov [rsp], rax
    mov rdi, r13
    test rdi, rdi
    jnz .Ltsdyn_parse_src_alloc
    mov edi, 1
.Ltsdyn_parse_src_alloc:
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_parse_nomem_entry
    mov rbx, [rsp]
    mov [rbx+16], rax
    mov [rbx+24], r13
    mov [rbx+8], r15
    mov rdi, rax
    mov rsi, r12
    mov rcx, r13
    cld
    rep movsb
    call .Ltsdyn_next_handle
    mov [rbx], rax
    mov [r14], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+48]
    mov [rbx+32], rdx
    mov [rcx+48], rbx
    xor eax, eax
    jmp .Ltsdyn_parse_out
.Ltsdyn_parse_nomem_entry:
    mov rdi, [rsp]
    call free@PLT
.Ltsdyn_parse_nomem:
    mov rdi, r15
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+128]
    mov eax, 5
    jmp .Ltsdyn_parse_out
.Ltsdyn_parse_inv:
    mov eax, 1
    jmp .Ltsdyn_parse_out
.Ltsdyn_parse_handle:
    mov eax, 2
    jmp .Ltsdyn_parse_out
.Ltsdyn_parse_unsup:
    mov eax, 8
.Ltsdyn_parse_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_tree_free:
    push rbx
    push r12
    push r13
    mov r12, rdi
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_unlink
    test rax, rax
    jz .Ltsdyn_tf_handle
    mov rbx, rax|}
(* drop nodes of this tree *)
; {|    lea r13, [rip + sa_ts_state]
    lea r13, [r13+56]
.Ltsdyn_tf_node_loop:
    mov rax, [r13]
    test rax, rax
    jz .Ltsdyn_tf_nodes_done
    cmp [rax+40], r12
    jne .Ltsdyn_tf_node_next
    mov rcx, [rax+48]
    mov [r13], rcx
    mov rdi, rax
    call free@PLT
    jmp .Ltsdyn_tf_node_loop
.Ltsdyn_tf_node_next:
    lea r13, [rax+48]
    jmp .Ltsdyn_tf_node_loop
.Ltsdyn_tf_nodes_done:
    mov rdi, [rbx+8]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+128]
    mov rdi, [rbx+16]
    call free@PLT
    mov rdi, rbx
    call free@PLT
    xor eax, eax
    jmp .Ltsdyn_tf_out
.Ltsdyn_tf_handle:
    mov eax, 2
.Ltsdyn_tf_out:
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_node_free:
    push rbx
    push r12
    push r13
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_unlink
    test rax, rax
    jz .Ltsdyn_nf_handle
    mov rdi, rax
    call free@PLT
    xor eax, eax
    jmp .Ltsdyn_nf_out
.Ltsdyn_nf_handle:
    mov eax, 2
.Ltsdyn_nf_out:
    pop r13
    pop r12
    pop rbx
    ret|} ]
  ;
  (* node readers: generated patterns, TSNode passed by value on
     the stack (32B), sret pointer in rdi shifting register args *)
  let node_stack_call idx =
    List.iter e
      [ "    sub rsp, 32";
        "    lea rsi, [rbx+8]";
        "    mov rdi, rsp";
        "    mov ecx, 32";
        "    cld";
        "    rep movsb";
        Printf.sprintf
          "    lea rax, [rip + sa_ts_state]\n    call qword ptr [rax+%d]"
          (88 + idx * 8);
        "    add rsp, 32" ]
  in
  (* tree_root *)
  List.iter e
    [ {|sa_ts_tree_root:
    test rsi, rsi
    jz .Ltsdyn_inv
    mov qword ptr [rsi], 0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov r12, rdi
    mov rbx, rsi
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_root_handle
    mov rsi, [rax+8]
    lea rdi, [rsp]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+136]
    lea rdi, [rsp]
    mov rsi, r12
    call .Ltsdyn_register_node
    test rax, rax
    jz .Ltsdyn_root_nomem
    mov [rbx], rax
    xor eax, eax
    jmp .Ltsdyn_root_out
.Ltsdyn_root_nomem:
    mov eax, 5
    jmp .Ltsdyn_root_out
.Ltsdyn_root_handle:
    mov eax, 2
.Ltsdyn_root_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* tree_sexp: rdi tree rsi buf rdx cap rcx out_len *)
; {|sa_ts_tree_sexp:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 80
    mov rbx, rsi
    mov r12, rdx
    mov r13, rcx
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_sexp_handle
    mov rsi, [rax+8]
    lea rdi, [rsp+32]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+136]
    lea rsi, [rsp+32]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+144]
    test rax, rax
    jz .Ltsdyn_sexp_io
    mov r14, rax
    mov rdi, rax
    call .Ltsdyn_strlen
    mov rdi, r14
    mov rsi, rax
    mov rdx, rbx
    mov rcx, r12
    mov r8, r13
    call .Ltsdyn_copyout
    mov r15d, eax
    mov rdi, r14
    call free@PLT
    mov eax, r15d
    jmp .Ltsdyn_sexp_out
.Ltsdyn_sexp_io:
    mov eax, 6
    jmp .Ltsdyn_sexp_out
.Ltsdyn_sexp_handle:
    mov eax, 2
.Ltsdyn_sexp_out:
    add rsp, 80
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* node_type: rdi node rsi buf rdx cap rcx out_len *)
; {|sa_ts_node_type:
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_ntype_handle
    mov rbx, rax|} ];
  node_stack_call 8;
  List.iter e
    [ {|    test rax, rax
    jz .Ltsdyn_ntype_io
    mov r15, rax
    mov rdi, rax
    call .Ltsdyn_strlen
    mov rdi, r15
    mov rsi, rax
    mov rdx, r12
    mov rcx, r13
    mov r8, r14
    call .Ltsdyn_copyout
    jmp .Ltsdyn_ntype_out
.Ltsdyn_ntype_io:
    mov eax, 6
    jmp .Ltsdyn_ntype_out
.Ltsdyn_ntype_handle:
    mov eax, 2
.Ltsdyn_ntype_out:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* node_text *)
; {|sa_ts_node_text:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_ntext_handle
    mov rbx, rax
    mov rdi, [rbx+40]
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_ntext_handle
    mov r15, rax|} ];
  node_stack_call 15;
  e "    mov [rsp], rax";
  node_stack_call 16;
  List.iter e
    [ {|    mov rcx, [rsp]
    cmp rax, [r15+24]
    ja .Ltsdyn_ntext_io
    cmp rcx, rax
    ja .Ltsdyn_ntext_io
    mov rdi, [r15+16]
    add rdi, rcx
    mov rsi, rax
    sub rsi, rcx
    mov rdx, r12
    mov rcx, r13
    mov r8, r14
    call .Ltsdyn_copyout
    jmp .Ltsdyn_ntext_out
.Ltsdyn_ntext_io:
    mov eax, 6
    jmp .Ltsdyn_ntext_out
.Ltsdyn_ntext_handle:
    mov eax, 2
.Ltsdyn_ntext_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* counts and flags *)
  List.iter
    (fun (name, idx, normalize) ->
      List.iter e
        [ name ^ ":";
          "    test rsi, rsi";
          "    jz .Ltsdyn_inv";
          "    mov dword ptr [rsi], 0";
          "    push rbx";
          "    push r12";
          "    push r13";
          "    mov r12, rsi";
          "    mov esi, 56";
          "    mov edx, 48";
          "    call .Ltsdyn_find";
          "    test rax, rax";
          "    jz .Ltsdyn_" ^ name ^ "_handle";
          "    mov rbx, rax" ];
      node_stack_call idx;
      if normalize then
        List.iter e
          [ "    test eax, eax";
            "    jz .Ltsdyn_" ^ name ^ "_store";
            "    mov eax, 1";
            ".Ltsdyn_" ^ name ^ "_store:" ];
      List.iter e
        [ "    mov [r12], eax";
          "    xor eax, eax";
          "    jmp .Ltsdyn_" ^ name ^ "_out";
          ".Ltsdyn_" ^ name ^ "_handle:";
          "    mov eax, 2";
          ".Ltsdyn_" ^ name ^ "_out:";
          "    pop r13";
          "    pop r12";
          "    pop rbx";
          "    ret" ])
    [ ("sa_ts_node_child_count", 10, false);
      ("sa_ts_node_named_child_count", 11, false);
      ("sa_ts_node_is_named", 18, true);
      ("sa_ts_node_is_missing", 19, true);
      ("sa_ts_node_has_error", 20, true) ];
  (* byte_range and points: pair of u32 outs *)
  List.iter
    (fun (name, idx_a, idx_b, point) ->
      List.iter e
        [ name ^ ":";
          "    test rsi, rsi";
          "    jz .Ltsdyn_inv";
          "    test rdx, rdx";
          "    jz .Ltsdyn_inv";
          "    mov dword ptr [rsi], 0";
          "    mov dword ptr [rdx], 0";
          "    push rbx";
          "    push r12";
          "    push r13";
          "    push r14";
          "    push r15";
          "    mov r12, rsi";
          "    mov r13, rdx";
          "    mov esi, 56";
          "    mov edx, 48";
          "    call .Ltsdyn_find";
          "    test rax, rax";
          "    jz .Ltsdyn_" ^ name ^ "_handle";
          "    mov rbx, rax" ];
      if point then begin
        node_stack_call idx_a;
        List.iter e
          [ "    mov [r12], eax";
            "    shr rax, 32";
            "    mov [r13], eax" ]
      end else begin
        node_stack_call idx_a;
        e "    mov [r12], eax";
        node_stack_call idx_b;
        e "    mov [r13], eax"
      end;
      List.iter e
        [ "    xor eax, eax";
          "    jmp .Ltsdyn_" ^ name ^ "_out";
          ".Ltsdyn_" ^ name ^ "_handle:";
          "    mov eax, 2";
          ".Ltsdyn_" ^ name ^ "_out:";
          "    pop r15";
          "    pop r14";
          "    pop r13";
          "    pop r12";
          "    pop rbx";
          "    ret" ])
    [ ("sa_ts_node_byte_range", 15, 16, false);
      ("sa_ts_node_start_point", 21, 21, true);
      ("sa_ts_node_end_point", 22, 22, true) ];
  (* child / child_by_field / parent: sret node results *)
  List.iter e
    [ {|sa_ts_node_child:
    test rcx, rcx
    jz .Ltsdyn_inv
    mov qword ptr [rcx], 0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov r12d, esi
    mov r13d, edx
    mov r14, rcx
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_child_handle
    mov rbx, rax
    mov r15, [rbx+40]
    lea rsi, [rbx+8]
    lea rdi, [rsp+32]
    mov ecx, 32
    cld
    rep movsb
    lea rsi, [rsp+32]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb|}
(* sret in rdi would clobber stack arg setup: node is at
         [rsp], sret temp must not overlap: use rsp+32 as sret
         only after copying node to [rsp] *)
; {|    lea rdi, [rsp+32]
    mov esi, r12d
    test r13d, r13d
    jz .Ltsdyn_child_plain
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+192]
    jmp .Ltsdyn_child_done
.Ltsdyn_child_plain:
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+184]
.Ltsdyn_child_done:
    lea rsi, [rsp+32]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+160]
    test eax, eax
    jnz .Ltsdyn_child_absent
    lea rdi, [rsp+32]
    mov rsi, r15
    call .Ltsdyn_register_node
    test rax, rax
    jz .Ltsdyn_child_nomem
    mov [r14], rax
.Ltsdyn_child_absent:
    xor eax, eax
    jmp .Ltsdyn_child_out
.Ltsdyn_child_nomem:
    mov eax, 5
    jmp .Ltsdyn_child_out
.Ltsdyn_child_handle:
    mov eax, 2
.Ltsdyn_child_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_node_child_by_field:
    test rcx, rcx
    jz .Ltsdyn_inv
    mov qword ptr [rcx], 0
    test rsi, rsi
    jz .Ltsdyn_inv
    test rdx, rdx
    jz .Ltsdyn_inv
    cmp rdx, 64
    ja .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_cbf_handle
    mov rbx, rax
    mov r15, [rbx+40]
    lea rsi, [rbx+8]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rdi, [rsp+32]
    mov rsi, r12
    mov edx, r13d
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+200]
    lea rsi, [rsp+32]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+160]
    test eax, eax
    jnz .Ltsdyn_cbf_absent
    lea rdi, [rsp+32]
    mov rsi, r15
    call .Ltsdyn_register_node
    test rax, rax
    jz .Ltsdyn_cbf_nomem
    mov [r14], rax
.Ltsdyn_cbf_absent:
    xor eax, eax
    jmp .Ltsdyn_cbf_out
.Ltsdyn_cbf_nomem:
    mov eax, 5
    jmp .Ltsdyn_cbf_out
.Ltsdyn_cbf_handle:
    mov eax, 2
.Ltsdyn_cbf_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_node_parent:
    test rsi, rsi
    jz .Ltsdyn_inv
    mov qword ptr [rsi], 0
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov r14, rsi
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_parent_handle
    mov rbx, rax
    mov r15, [rbx+40]
    lea rsi, [rbx+8]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rdi, [rsp+32]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+224]
    lea rsi, [rsp+32]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+160]
    test eax, eax
    jnz .Ltsdyn_parent_absent
    lea rdi, [rsp+32]
    mov rsi, r15
    call .Ltsdyn_register_node
    test rax, rax
    jz .Ltsdyn_parent_nomem
    mov [r14], rax
.Ltsdyn_parent_absent:
    xor eax, eax
    jmp .Ltsdyn_parent_out
.Ltsdyn_parent_nomem:
    mov eax, 5
    jmp .Ltsdyn_parent_out
.Ltsdyn_parent_handle:
    mov eax, 2
.Ltsdyn_parent_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* batch B (12 surfaces): query entry 24B (handle, raw, next+16,
     list state+64), cursor entry 56B (handle, raw, tree_handle+16,
     has_match+24, TSQueryMatch 16B at +32, next+48, list
     state+72).  Constructors (query_new, cursor_new,
     parse_incremental) ensure the core; the rest are registry-only
     so unknown handles are 2 even with no core, as in ts_stubs.c.
     Fn table: query_new+272 delete+280 pattern+288 capture+296
     capture_name+304 cursor_new+312 delete+320 exec+328
     next_match+336 tree_edit+344. *)
  List.iter e
    [ {|sa_ts_query_new:
    test r8, r8
    jz .Ltsdyn_inv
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
    mov r15, r8
    mov [rsp], r9
    mov rax, [rsp+96]
    mov [rsp+8], rax
    mov qword ptr [r15], 0
    test r9, r9
    jz .Ltsdyn_qn_kind_clear
    mov dword ptr [r9], 0
.Ltsdyn_qn_kind_clear:
    mov rax, [rsp+8]
    test rax, rax
    jz .Ltsdyn_qn_validate
    mov dword ptr [rax], 0
.Ltsdyn_qn_validate:
    test rbx, rbx
    jz .Ltsdyn_qn_inv
    test r12, r12
    jz .Ltsdyn_qn_inv
    cmp r12, 64
    ja .Ltsdyn_qn_inv
    mov rdi, rbx
    mov rsi, r12
    call .Ltsdyn_lang_ok
    test eax, eax
    jnz .Ltsdyn_qn_inv
    test r13, r13
    jz .Ltsdyn_qn_inv
    mov rax, 4294967295
    cmp r14, rax
    ja .Ltsdyn_qn_inv
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_qn_unsup
    mov rdi, rbx
    mov rsi, r12
    call .Ltsdyn_load_language
    test rax, rax
    jz .Ltsdyn_qn_notfound
    mov [rsp+24], rax
    mov rdi, rax
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+112]
    cmp eax, 13
    jb .Ltsdyn_qn_unsup
    cmp eax, 15
    ja .Ltsdyn_qn_unsup
    mov dword ptr [rsp+16], 0
    mov dword ptr [rsp+20], 0
    mov rdi, [rsp+24]
    mov rsi, r13
    mov edx, r14d
    lea rcx, [rsp+16]
    lea r8, [rsp+20]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+272]
    test rax, rax
    jz .Ltsdyn_qn_compile_fail
    mov [rsp+24], rax
    mov edi, 24
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_qn_nomem
    mov rbx, rax
    mov rax, [rsp+24]
    mov [rbx+8], rax
    call .Ltsdyn_next_handle
    mov [rbx], rax
    mov [r15], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+64]
    mov [rbx+16], rdx
    mov [rcx+64], rbx
    xor eax, eax
    jmp .Ltsdyn_qn_out
.Ltsdyn_qn_compile_fail:
    mov rax, [rsp]
    test rax, rax
    jz .Ltsdyn_qn_fail_kind
    mov ecx, [rsp+16]
    mov [rax], ecx
.Ltsdyn_qn_fail_kind:
    mov rax, [rsp+8]
    test rax, rax
    jz .Ltsdyn_qn_inv
    mov ecx, [rsp+20]
    mov [rax], ecx
    jmp .Ltsdyn_qn_inv
.Ltsdyn_qn_nomem:
    mov rdi, [rsp+24]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+280]
    mov eax, 5
    jmp .Ltsdyn_qn_out
.Ltsdyn_qn_notfound:
    mov eax, 3
    jmp .Ltsdyn_qn_out
.Ltsdyn_qn_unsup:
    mov eax, 8
    jmp .Ltsdyn_qn_out
.Ltsdyn_qn_inv:
    mov eax, 1
.Ltsdyn_qn_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_query_cursor_new:
    test rdi, rdi
    jz .Ltsdyn_inv
    mov qword ptr [rdi], 0
    push rbx
    push r12
    push r13
    mov rbx, rdi
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_cun_unsup
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+312]
    test rax, rax
    jz .Ltsdyn_cun_io
    mov r12, rax
    mov edi, 56
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_cun_nomem
    mov r13, rax
    mov [r13+8], r12
    mov qword ptr [r13+16], 0
    mov qword ptr [r13+24], 0
    mov qword ptr [r13+32], 0
    mov qword ptr [r13+40], 0
    call .Ltsdyn_next_handle
    mov [r13], rax
    mov [rbx], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+72]
    mov [r13+48], rdx
    mov [rcx+72], r13
    xor eax, eax
    jmp .Ltsdyn_cun_out
.Ltsdyn_cun_nomem:
    mov rdi, r12
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+320]
    mov eax, 5
    jmp .Ltsdyn_cun_out
.Ltsdyn_cun_io:
    mov eax, 6
    jmp .Ltsdyn_cun_out
.Ltsdyn_cun_unsup:
    mov eax, 8
.Ltsdyn_cun_out:
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_query_free:
    push rbx
    push r12
    push r13
    mov esi, 64
    mov edx, 16
    call .Ltsdyn_unlink
    test rax, rax
    jz .Ltsdyn_qf_handle
    mov rbx, rax
    mov rdi, [rbx+8]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+280]
    mov rdi, rbx
    call free@PLT
    xor eax, eax
    jmp .Ltsdyn_qf_out
.Ltsdyn_qf_handle:
    mov eax, 2
.Ltsdyn_qf_out:
    pop r13
    pop r12
    pop rbx
    ret
sa_ts_query_cursor_free:
    push rbx
    push r12
    push r13
    mov esi, 72
    mov edx, 48
    call .Ltsdyn_unlink
    test rax, rax
    jz .Ltsdyn_cuf_handle
    mov rbx, rax
    mov rdi, [rbx+8]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+320]
    mov rdi, rbx
    call free@PLT
    xor eax, eax
    jmp .Ltsdyn_cuf_out
.Ltsdyn_cuf_handle:
    mov eax, 2
.Ltsdyn_cuf_out:
    pop r13
    pop r12
    pop rbx
    ret|} ];
  (* query counts: out cleared before the handle check *)
  List.iter
    (fun (name, off) ->
      List.iter e
        [ name ^ ":";
          "    test rsi, rsi";
          "    jz .Ltsdyn_inv";
          "    mov dword ptr [rsi], 0";
          "    push rbx";
          "    push r12";
          "    push r13";
          "    mov r12, rsi";
          "    mov esi, 64";
          "    mov edx, 16";
          "    call .Ltsdyn_find";
          "    test rax, rax";
          "    jz .Ltsdyn_" ^ name ^ "_handle";
          "    mov rdi, [rax+8]";
          "    lea rax, [rip + sa_ts_state]";
          Printf.sprintf "    call qword ptr [rax+%d]" off;
          "    mov [r12], eax";
          "    xor eax, eax";
          "    jmp .Ltsdyn_" ^ name ^ "_out";
          ".Ltsdyn_" ^ name ^ "_handle:";
          "    mov eax, 2";
          ".Ltsdyn_" ^ name ^ "_out:";
          "    pop r13";
          "    pop r12";
          "    pop rbx";
          "    ret" ])
    [ ("sa_ts_query_pattern_count", 288);
      ("sa_ts_query_capture_count", 296) ];
  List.iter e
    [ (* capture_name: handle, then index, then copyOut *)
{|sa_ts_query_capture_name:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov r12d, esi
    mov r13, rdx
    mov r14, rcx
    mov r15, r8
    mov esi, 64
    mov edx, 16
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qcn_handle
    mov rbx, rax
    mov rdi, [rbx+8]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+296]
    cmp r12d, eax
    jae .Ltsdyn_qcn_inv
    mov rdi, [rbx+8]
    mov esi, r12d
    lea rdx, [rsp]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+304]
    test rax, rax
    jz .Ltsdyn_qcn_io
    mov rdi, rax
    mov esi, dword ptr [rsp]
    mov rdx, r13
    mov rcx, r14
    mov r8, r15
    call .Ltsdyn_copyout
    jmp .Ltsdyn_qcn_out
.Ltsdyn_qcn_io:
    mov eax, 6
    jmp .Ltsdyn_qcn_out
.Ltsdyn_qcn_inv:
    mov eax, 1
    jmp .Ltsdyn_qcn_out
.Ltsdyn_qcn_handle:
    mov eax, 2
.Ltsdyn_qcn_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* exec: cursor, query, node handle order; TSNode by value *)
; {|sa_ts_query_exec:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 32
    mov r12, rsi
    mov r13, rdx
    mov esi, 72
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qe_handle
    mov rbx, rax
    mov rdi, r12
    mov esi, 64
    mov edx, 16
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qe_handle
    mov r14, [rax+8]
    mov rdi, r13
    mov esi, 56
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qe_handle
    mov r15, rax
    lea rsi, [r15+8]
    mov rdi, rsp
    mov ecx, 32
    cld
    rep movsb
    mov rdi, [rbx+8]
    mov rsi, r14
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+328]
    mov rax, [r15+40]
    mov [rbx+16], rax
    mov qword ptr [rbx+24], 0
    xor eax, eax
    jmp .Ltsdyn_qe_out
.Ltsdyn_qe_handle:
    mov eax, 2
.Ltsdyn_qe_out:
    add rsp, 32
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* next_match: outs checked, then cleared, then handle *)
; {|sa_ts_query_next_match:
    test rsi, rsi
    jz .Ltsdyn_inv
    test rdx, rdx
    jz .Ltsdyn_inv
    test rcx, rcx
    jz .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov r12, rsi
    mov r13, rdx
    mov r14, rcx
    mov dword ptr [r12], 0
    mov dword ptr [r13], 0
    mov dword ptr [r14], 0
    mov esi, 72
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qnm_handle
    mov rbx, rax
    mov rdi, [rbx+8]
    lea rsi, [rsp]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+336]
    test eax, eax
    jz .Ltsdyn_qnm_exhausted
    mov rax, [rsp]
    mov [rbx+32], rax
    mov rax, [rsp+8]
    mov [rbx+40], rax
    mov qword ptr [rbx+24], 1
    mov dword ptr [r12], 1
    movzx eax, word ptr [rsp+4]
    mov [r13], eax
    movzx eax, word ptr [rsp+6]
    mov [r14], eax
    xor eax, eax
    jmp .Ltsdyn_qnm_out
.Ltsdyn_qnm_exhausted:
    mov qword ptr [rbx+24], 0
    xor eax, eax
    jmp .Ltsdyn_qnm_out
.Ltsdyn_qnm_handle:
    mov eax, 2
.Ltsdyn_qnm_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* match_capture: TSQueryCapture is 40B (node 32 + index) *)
; {|sa_ts_query_match_capture:
    test rdx, rdx
    jz .Ltsdyn_inv
    test rcx, rcx
    jz .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    mov r12, rdx
    mov r13, rcx
    mov r14d, esi
    mov qword ptr [r12], 0
    mov dword ptr [r13], 0
    mov esi, 72
    mov edx, 48
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_qmc_handle
    mov rbx, rax
    cmp qword ptr [rbx+24], 0
    je .Ltsdyn_qmc_inv
    movzx eax, word ptr [rbx+38]
    cmp r14d, eax
    jae .Ltsdyn_qmc_absent
    mov rax, [rbx+40]
    test rax, rax
    jz .Ltsdyn_qmc_io
    mov ecx, r14d
    lea rcx, [rcx+rcx*4]
    shl rcx, 3
    add rax, rcx
    mov r15, rax
    mov rdi, rax
    mov rsi, [rbx+16]
    call .Ltsdyn_register_node
    test rax, rax
    jz .Ltsdyn_qmc_nomem
    mov [r12], rax
    mov eax, [r15+32]
    mov [r13], eax
    xor eax, eax
    jmp .Ltsdyn_qmc_out
.Ltsdyn_qmc_absent:
    xor eax, eax
    jmp .Ltsdyn_qmc_out
.Ltsdyn_qmc_io:
    mov eax, 6
    jmp .Ltsdyn_qmc_out
.Ltsdyn_qmc_nomem:
    mov eax, 5
    jmp .Ltsdyn_qmc_out
.Ltsdyn_qmc_inv:
    mov eax, 1
    jmp .Ltsdyn_qmc_out
.Ltsdyn_qmc_handle:
    mov eax, 2
.Ltsdyn_qmc_out:
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* tree_edit: TSInputEdit 36B, nine u32 fields in arg order *)
; {|sa_ts_tree_edit:
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 48
    mov [rsp], esi
    mov [rsp+4], edx
    mov [rsp+8], ecx
    mov [rsp+12], r8d
    mov [rsp+16], r9d
    mov eax, [rsp+96]
    mov [rsp+20], eax
    mov eax, [rsp+104]
    mov [rsp+24], eax
    mov eax, [rsp+112]
    mov [rsp+28], eax
    mov eax, [rsp+120]
    mov [rsp+32], eax
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_te_handle
    mov rdi, [rax+8]
    lea rsi, [rsp]
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+344]
    xor eax, eax
    jmp .Ltsdyn_te_out
.Ltsdyn_te_handle:
    mov eax, 2
.Ltsdyn_te_out:
    add rsp, 48
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret|}
(* parse_incremental: old_tree 0 is 1 before out clearing *)
; {|sa_ts_parse_incremental:
    test rsi, rsi
    jz .Ltsdyn_inv
    test r8, r8
    jz .Ltsdyn_inv
    mov qword ptr [r8], 0
    test rdx, rdx
    jz .Ltsdyn_inv
    mov rax, 4294967295
    cmp rcx, rax
    ja .Ltsdyn_inv
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub rsp, 16
    mov rbx, rdi
    mov [rsp+8], rsi
    mov r12, rdx
    mov r13, rcx
    mov r14, r8
    call .Ltsdyn_ensure
    test eax, eax
    jz .Ltsdyn_pi_unsup
    mov rdi, rbx
    mov esi, 40
    mov edx, 16
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_pi_handle
    mov rax, [rax+8]
    mov [rsp], rax
    mov rdi, [rsp+8]
    mov esi, 48
    mov edx, 32
    call .Ltsdyn_find
    test rax, rax
    jz .Ltsdyn_pi_handle
    mov rsi, [rax+8]
    mov rdi, [rsp]
    mov rdx, r12
    mov ecx, r13d
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+120]
    test rax, rax
    jz .Ltsdyn_pi_inv
    mov r15, rax
    mov edi, 40
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_pi_nomem
    mov [rsp], rax
    mov rdi, r13
    test rdi, rdi
    jnz .Ltsdyn_pi_src_alloc
    mov edi, 1
.Ltsdyn_pi_src_alloc:
    call malloc@PLT
    test rax, rax
    jz .Ltsdyn_pi_nomem_entry
    mov rbx, [rsp]
    mov [rbx+16], rax
    mov [rbx+24], r13
    mov [rbx+8], r15
    mov rdi, rax
    mov rsi, r12
    mov rcx, r13
    cld
    rep movsb
    call .Ltsdyn_next_handle
    mov [rbx], rax
    mov [r14], rax
    lea rcx, [rip + sa_ts_state]
    mov rdx, [rcx+48]
    mov [rbx+32], rdx
    mov [rcx+48], rbx
    xor eax, eax
    jmp .Ltsdyn_pi_out
.Ltsdyn_pi_nomem_entry:
    mov rdi, [rsp]
    call free@PLT
.Ltsdyn_pi_nomem:
    mov rdi, r15
    lea rax, [rip + sa_ts_state]
    call qword ptr [rax+128]
    mov eax, 5
    jmp .Ltsdyn_pi_out
.Ltsdyn_pi_inv:
    mov eax, 1
    jmp .Ltsdyn_pi_out
.Ltsdyn_pi_handle:
    mov eax, 2
    jmp .Ltsdyn_pi_out
.Ltsdyn_pi_unsup:
    mov eax, 8
.Ltsdyn_pi_out:
    add rsp, 16
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    ret
.Ltsdyn_env_name: .asciz "SA_TREE_SITTER_DIR"
.Ltsdyn_empty: .asciz ""
.Ltsdyn_core_suffix: .asciz "/libtree-sitter.so"
.Ltsdyn_core_name: .asciz "libtree-sitter.so"
.Ltsdyn_core_soname: .asciz "libtree-sitter.so.0"
.Ltsdyn_abi_name: .asciz "ts_language_abi_version"
.Ltsdyn_grammar_mid: .asciz "/libtree-sitter-"
.Ltsdyn_grammar_bare: .asciz "libtree-sitter-"
.Ltsdyn_so_ext: .asciz ".so"
.Ltsdyn_lang_prefix: .asciz "tree_sitter_"|} ];
  List.iteri
    (fun i s ->
      e (Printf.sprintf ".Ltsdyn_sym%d: .asciz \"%s\"" i (String.escaped s)))
    ts_symbols;
  e "    .section .data.rel.ro";
  e "    .p2align 3";
  e ".Ltsdyn_sym_table:";
  List.iteri (fun i _ -> e (Printf.sprintf "    .quad .Ltsdyn_sym%d" i))
    ts_symbols;
  e "    .text"
