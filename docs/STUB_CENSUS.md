# Stub census (照抄口径)

真值源: sci Zig 版。逐函数照抄语义/错误码/边界, 不重新设计。
本机可选库实测 (ldconfig): 有 libssl.so.3 / libcrypto.so.3 / libssh.so.4 / libcrypt.so.1;
无 libssh2。2026-12-17 用户批准装库: libngtcp2.so.9 / libngtcp2_crypto_gnutls.so.2 / libnghttp3.so.3 / libtree-sitter.so.0 / libsecret-1.so.0 / libgnutls.so.30 已装。缺库时 caps reason 点名缺库与 apt 包名。
sci 语义: dlopen 库在则真实现, 不在则 supported=0 + 构造器 UNSUPPORTED。
ASM 静态 syscall-only 不能 dlopen, 同等语义靠原生实现; interp 可 dlopen (C stub) 或原生。2026-12-17 用户批准 A 路线: opt-in --link=dynamic 时 ASM 经 __libc_start_main 入口 dlopen 可选库 (默认静态字节不变), 缺库保持 probe/caps/apt 提示。

## ssh (26) — 照抄源 src/runtime/sa_ssh.zig + sa_ssh_server.zig (dlopen libssh2 client / libssh server)

interp client+server 全 26 面已原生实现 (supported flags=3):
client connect/fingerprint/auth_password/auth_keyfile (未加密
ed25519 OpenSSH/PKCS8)/exec/sftp/session_close + buffer 三件套;
server 13 pending 状态机 (listen/accept/auth_next/accept/deny/
channel_accept/channel_exec/channel write/read/send_exit/close/
bind_close/session_close, hostkey 未加密 ed25519 文件)。
系统 OpenSSH pubkey (query+signed) 与 SA client password
(deny 后 accept) 双会话互通验证。ASM S1 已落地 (flags=1 client):
client_connect 真做 TCP/版本交换/KEXINIT 协商校验/curve25519-sha256
ECDH/ssh-ed25519 hostkey 验签 (H)/密钥派生 A-D/NEWKEYS/
aes256/128-gcm@openssh.com seal+open packet 层 (双路 aes128 回退 + curve25519-sha256@libssh.org 别名, per-direction key_len, OpenSSH 强制 aes128/别名互通); hostkey_fingerprint
(base64 SHA256, 截断 9) 与 auth_password (service+password,
错密 4) 及 session_close 真实现, e2e 对 interp server 12 项校验。
ASM S2 keyfile 未加密+exec、S2b 加密钥 (bcrypt_pbkdf+aes256-ctr, 错密/无密回 4) 已真; S3a sftp channel+stat 已真 (subsystem/INIT/VERSION/STAT, miss 回 3); S3b sftp read/write 已真 (OPEN/READ 32768 循环/EOF, WRITE|CREAT|TRUNC 32768 分块, CLOSE 收尾, miss 回 6, ASM 读上限 4MiB); S4a server listen/accept 已真 (hostkey 未加密 ed25519 加载/TCP listen/accept 内完成 banner+KEXINIT+curve25519 ECDH+hostkey 签 H+NEWKEYS, GCM 方向槽互换, bind/session close 真, flags 保持 1); S4b server auth pending 已真 (service request/password deny-accept/publickey query PK_OK+signed ed25519 验签/double-pending 与 authed 错误码, OpenSSH pubkey 互通, flags 保持 1); S4c server channel 已真 (channel_accept session 确认/非 session 拒绝、channel_exec exec/shell 与 pty/env 泵、channel write/read/send_exit/close 窗口纪律、session_close disconnect, OpenSSH 与 interp 客户端 exec 互通), ASM flags 翻 3 与 interp 一致。
interp probe 剩余 0 (quic18/http3 11 已真, QI1/QI2)。
keyring interp 已真实现 (C stub dlopen libsecret-1.so.0, 假库夹具
19 项校验, 本机无 libsecret 时 available=0/unsupported=8 与 sci
一致); ASM dynamic 已真 (U2 loader+U3 keyring dlopen libsecret, 假库夹具同源 23 项校验, 缺库 available=0/8), ASM static 保持 probe。
quic/http3 interp 已真 (QI1/QI2: quic_stubs.c dlopen ngtcp2+
ngtcp2_crypto_gnutls+gnutls+nghttp3, raw stream echo 与 HTTP/3
GET loopback 双闭环, supported=1; 缺库 supported=0/构造器 -1,
caps reason 点名缺库+apt 包名)。ASM dynamic U5 loader 已真
(四库独立 dlopen、61 符号全有全无、SA_QUIC_LIB_DIR 权威目录、
caps 真布尔+首缺库 apt 提示); ASM dynamic U6a raw QUIC +
U6b HTTP/3 协议机已真 (lib/quic_h3_asm.ml, session/bind/
submit/next/field/response/status/read loopback, supported 与
protocolMachine 随四库齐翻 true, 缺库 supported=0+caps apt 提示),
ASM static 保持 probe。tree_sitter ASM dynamic U4a/U4b 34 面已真。

- sa_std_ssh_auth_keyfile (sa_std/crypto/ssh.sai)
- sa_std_ssh_auth_password (sa_std/crypto/ssh.sai)
- sa_std_ssh_buffer_data (sa_std/crypto/ssh.sai)
- sa_std_ssh_buffer_free (sa_std/crypto/ssh.sai)
- sa_std_ssh_buffer_len (sa_std/crypto/ssh.sai)
- sa_std_ssh_channel_close (sa_std/crypto/ssh.sai)
- sa_std_ssh_channel_read (sa_std/crypto/ssh.sai)
- sa_std_ssh_channel_send_exit (sa_std/crypto/ssh.sai)
- sa_std_ssh_channel_write (sa_std/crypto/ssh.sai)
- sa_std_ssh_client_connect (sa_std/crypto/ssh.sai)
- sa_std_ssh_exec (sa_std/crypto/ssh.sai)
- sa_std_ssh_hostkey_fingerprint (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_accept (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_auth_accept (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_auth_deny (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_auth_next (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_bind_close (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_channel_accept (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_channel_exec (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_listen (sa_std/crypto/ssh.sai)
- sa_std_ssh_server_session_close (sa_std/crypto/ssh.sai)
- sa_std_ssh_session_close (sa_std/crypto/ssh.sai)
- sa_std_ssh_sftp_read (sa_std/crypto/ssh.sai)
- sa_std_ssh_sftp_stat (sa_std/crypto/ssh.sai)
- sa_std_ssh_sftp_write (sa_std/crypto/ssh.sai)
- sa_std_ssh_supported (sa_std/crypto/ssh.sai)

## tree_sitter (34) — 照抄源 src/runtime/sa_tree_sitter.zig (dlopen libtree-sitter + grammars)

批 A 22 面 + 批 B 12 面 interp 已真实现 34/34 (lib/ts_stubs.c
dlopen core+grammar, 句柄注册表在 C 侧, 假库夹具 143 项校验;
available 要求全部 33 符号全有全无; 本机无 libtree-sitter 时
available=0/构造器 8/句柄类 2 与 sci 一致); ASM dynamic U4a+U4b
批 A 22 面 + 批 B 12 面已真 34/34 (dlopen core+grammar、
parser/tree/node/query/cursor 注册表、TSNode 按值 ABI、
query 编译错误 offset/kind、match capture、tree_edit +
增量解析, 假库夹具 44+72=116 项校验, 缺目录 probe 语义,
缺符号 available=0); ASM static 保持 probe。

- sa_ts_available (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_byte_range (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_child (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_child_by_field (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_child_count (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_end_point (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_free (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_has_error (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_is_missing (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_is_named (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_named_child_count (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_parent (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_start_point (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_text (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_node_type (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_parse (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_parse_incremental (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_parser_free (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_parser_new (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_parser_set_language (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_capture_count (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_capture_name (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_cursor_free (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_cursor_new (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_exec (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_free (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_match_capture (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_new (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_next_match (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_query_pattern_count (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_tree_edit (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_tree_free (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_tree_root (sa_std/tree_sitter/tree_sitter.sai)
- sa_ts_tree_sexp (sa_std/tree_sitter/tree_sitter.sai)

## quic (18) — 照抄源 src/runtime/sa_quic.zig + sa_quic/ (dlopen ngtcp2/gnutls)

- sa_std_quic_buffer_data (sa_std/net/quic.sai)
- sa_std_quic_buffer_free (sa_std/net/quic.sai)
- sa_std_quic_buffer_len (sa_std/net/quic.sai)
- sa_std_quic_capabilities_json (sa_std/net/quic.sai)
- sa_std_quic_client_connect (sa_std/net/quic.sai)
- sa_std_quic_conn_close (sa_std/net/quic.sai)
- sa_std_quic_conn_handshake_completed (sa_std/net/quic.sai)
- sa_std_quic_conn_poll (sa_std/net/quic.sai)
- sa_std_quic_constants_json (sa_std/net/quic.sai)
- sa_std_quic_endpoint_create (sa_std/net/quic.sai)
- sa_std_quic_endpoint_destroy (sa_std/net/quic.sai)
- sa_std_quic_server_accept (sa_std/net/quic.sai)
- sa_std_quic_server_listen (sa_std/net/quic.sai)
- sa_std_quic_server_poll (sa_std/net/quic.sai)
- sa_std_quic_stream_open (sa_std/net/quic.sai)
- sa_std_quic_stream_read (sa_std/net/quic.sai)
- sa_std_quic_stream_write (sa_std/net/quic.sai)
- sa_std_quic_supported (sa_std/net/quic.sai)

## http3 (11) — 照抄源 src/runtime/sa_quic.zig (dlopen nghttp3)

- sa_std_http3_constants_json (sa_std/net/quic.sai)
- sa_std_http3_request_field (sa_std/net/quic.sai)
- sa_std_http3_response_status (sa_std/net/quic.sai)
- sa_std_http3_server_next_request (sa_std/net/quic.sai)
- sa_std_http3_session_bind (sa_std/net/quic.sai)
- sa_std_http3_session_create (sa_std/net/quic.sai)
- sa_std_http3_session_destroy (sa_std/net/quic.sai)
- sa_std_http3_stream_read (sa_std/net/quic.sai)
- sa_std_http3_submit_request (sa_std/net/quic.sai)
- sa_std_http3_submit_response (sa_std/net/quic.sai)
- sa_std_http3_supported (sa_std/net/quic.sai)

## dtls (11) — 照抄源 src/runtime/sa_dtls.zig (dlopen OpenSSL)

双路已真 (DTLS 1.2 ECDHE P-256 + AES-GCM, supported=1):
interp 原生 session; ASM B1 ctx + B2 cookie/flight/accept/read/
write/close 原生 (stateless HMAC cookie + HelloVerifyRequest,
ServerHello/Cert/SKE/SHD flight, epoch-1 AEAD Finished 验/发,
openssl s_client -dtls1_2 验证链+echo 双路 e2e)。AES-256 套件
已补 SHA384 PRF + transcript hash 双路 (d742563, RFC 5288,
openssl ECDHE-RSA-AES256-GCM-SHA384 e2e)。
证书签名双路: RSA (0401/0501/0601 回退) / RSA-PSS
(0809/080a/080b) / EC P-256 (0403) / EC P-384 (0503) /
Ed25519 (0807), openssl s_client -dtls1_2 限定 cipher/sigalgs
双路 e2e。ASM epoch0 handshake 分片重组已真 (CH/CKE 双槽 seen 重组,
乱序/重复片 MITM 代理 e2e); 明文缓冲 16384 上限。

- sa_std_dtls_buffer_data (sa_std/net/dtls.sai)
- sa_std_dtls_buffer_free (sa_std/net/dtls.sai)
- sa_std_dtls_buffer_len (sa_std/net/dtls.sai)
- sa_std_dtls_server_accept (sa_std/net/dtls.sai)
- sa_std_dtls_server_close (sa_std/net/dtls.sai)
- sa_std_dtls_server_ctx_create (sa_std/net/dtls.sai)
- sa_std_dtls_server_ctx_free (sa_std/net/dtls.sai)
- sa_std_dtls_server_read (sa_std/net/dtls.sai)
- sa_std_dtls_server_write (sa_std/net/dtls.sai)
- sa_std_dtls_status_json (sa_std/net/dtls.sai)
- sa_std_dtls_supported (sa_std/net/dtls.sai)

## tls_server (18) — 照抄源 src/runtime/sa_tls_server.zig (dlopen OpenSSL)

interp 全 18 面原生 TLS1.3 真实现。ASM S1 ctx 生命周期
(create/create_memory/free/set_alpn/set_version_bounds) + S2
accept/read/write/close/negotiated_json/session_verify_result/
supported=1/status_json supported:true 已真实现 (原生 TLS1.3,
X25519 + 1301/1302/1303 三套件 (服务端优先 1301>1302>1303,
1303 ChaCha20-Poly1305 双路 openssl 限定套件 e2e); RSA/RSA-PSS 走 PSS 三档回退
(0804>0805>0806 / 0809>080a>080b, 服务端偏好序与 interp 一致,
openssl -client_sigalgs 限定 0805/0806 双路 e2e),
EC P-256 走 ECDSA-SHA256, Ed25519; python ssl 客户端真验证
链+ALPN 服务端优先+echo 三类密钥 e2e)。status_json backend
为 "native-ocaml" (偏差5, 与 interp 一致, 非 sci 的 "openssl")。
Server HRR 双路已真 (缺 x25519 share 但 supported_groups 含
x25519 时发 HRR 选 x25519, 合成 transcript, openssl -groups
P-256:X25519 双路 e2e); EC P-384 签名/验签双路已真。
partial: 无 PSK/session ticket。
ASM S3 mTLS 已真: ctx_require_client_cert (CA 文件/默认路径、
锚点解析替换、失败不改旧状态) + accept CertificateRequest +
客户端链捕获 + 链验证 (有效期/路径构建/验签, 码 9/10/20/21) +
CertificateVerify 验签 (alg 与叶子公钥种类配对); 无证书/链坏
accept -100 (alert 116/48/42), CV 坏 -5 (alert 51)。mTLS partial:
不查 EKU/basicConstraints/吊销, 锚点有效期不查, 重复 require
替换非累积 (同 interp), 呈现链 cap 8、锚点 cap 512。
S3c peer_cert_chain_json ASM 已真: session 存呈现链, 渲染 subject/issuer spaced 名、指纹、CN、SAN dns/ip (IPv6 冒号 hex 照 sci)、有效期、serial; 空链 {"certificates":[]}; 解析失败退化 fields_parsed:false 形状同 interp。tls_server ASM 18 面全真。

- sa_std_tls_server_accept (sa_std/net/tls_server.sai)
- sa_std_tls_server_buffer_data (sa_std/net/tls_server.sai)
- sa_std_tls_server_buffer_free (sa_std/net/tls_server.sai)
- sa_std_tls_server_buffer_len (sa_std/net/tls_server.sai)
- sa_std_tls_server_close (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_create (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_create_memory (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_free (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_require_client_cert (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_set_alpn (sa_std/net/tls_server.sai)
- sa_std_tls_server_ctx_set_version_bounds (sa_std/net/tls_server.sai)
- sa_std_tls_server_negotiated_json (sa_std/net/tls_server.sai)
- sa_std_tls_server_peer_cert_chain_json (sa_std/net/tls_server.sai)
- sa_std_tls_server_read (sa_std/net/tls_server.sai)
- sa_std_tls_server_session_verify_result (sa_std/net/tls_server.sai)
- sa_std_tls_server_status_json (sa_std/net/tls_server.sai)
- sa_std_tls_server_supported (sa_std/net/tls_server.sai)
- sa_std_tls_server_write (sa_std/net/tls_server.sai)

## tls_shaped (15) — 照抄源 src/runtime/sa_tls_shaped*.zig (dlopen OpenSSL)

- sa_std_tls_shaped_buffer_data (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_buffer_free (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_buffer_len (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_close (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_connect (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_hello_ja3 (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_hello_ja3_string (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_hello_ja4 (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_negotiated_json (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_peer_cert_chain_json (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_read (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_session_blob (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_start_tls (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_supported (sa_std/net/tls_client.sai)
- sa_std_tls_shaped_write (sa_std/net/tls_client.sai)

## bcrypt (2) — 照抄源 src/runtime/sa_crypto.zig (dlopen libcrypt)

双路原生 EksBlowfish 已真。

- sa_bcrypt_hash (sa_std/crypto/crypto.sai)
- sa_bcrypt_verify (sa_std/crypto/crypto.sai)

## keyring (4) — 照抄源 src/runtime/sa_crypto_keyring.zig (dlopen libsecret)

- sa_keyring_available (sa_std/crypto/crypto.sai)
- sa_keyring_get (sa_std/crypto/crypto.sai)
- sa_keyring_remove (sa_std/crypto/crypto.sai)
- sa_keyring_set (sa_std/crypto/crypto.sai)

## 合计 (2026-12-17 刷新, U6b)

家族总面 139: 双路全真 139 (ssh26+tls_server18+tls_shaped15+dtls11+
bcrypt2+tree_sitter34+keyring4+quic18+http3 11; ts/keyring/quic/http3
的 ASM 真实现走 --link=dynamic dlopen, 缺库 probe+caps apt 提示);
双路 probe 0。
interp probe 剩余 0; ASM dynamic probe 剩余 0; ASM static probe 67
(tree_sitter34+keyring4+quic18+http3 11, 静态无 dlopen 照 sci 缺库语义)。
计数口径: probe 按家族计 (supported=0 且无有效会话句柄可创建;
家族内 JSON/buffer/available 子面功能性不单独扣减)。复核 grep:
census 清单 grep -c '^- sa' =139; ASM 标签 grep -oE '"sa_ts_[a-z0-9_]+:"'
lib/emit_asm.ml | sort -u (dtls 回退桩同名标签须 sort -u, 否则多计 4);
interp dispatch 同理 sort -u, keyring 须排除 C 桩 *_c 后缀名。
tls_client ASM 证书验证已真 (非 insecure 必验链+主机名+CA 锚点);
http2 server 仅 perform_server_handshake 与 sci 对等, 非 stub。
http retry: interp 已按 sci httpRequestExec 落地 (429/5xx/传输错误
5 次重试, 退避 1/2/4/8/16s, Retry-After 封顶 300s; v2/sse_post 单次);
ASM http retry 已对齐 (wrapper+once 分流, 双路 mock 计数一致)。dtls ASM 原生 1.2 已完成
(B1 ctx + B2 cookie/flight/epoch AEAD/read-write/close, supported=1)。

## 部分 stub (interp 真 / ASM 缺, 或反之)

- tls_client ASM 验证模式: 已真 (connect/connect_config/start_tls/read/write/close/add_ca_file, 非 insecure 必验链); peer_cert_json 双路 -1
- wss ASM: 已真实现 (a9a04b2, ws over ASM TLS transport, test_wss_client interp+ASM 双跑); 旧登记已过期
- http2 server session: 仅 perform_server_handshake, 无 server 请求处理; 照抄源 src/runtime/sa_http2.zig
- va_* / native escape 非空: 双路响亮报错 (sci 同为边界)
- quic/http3 (29): interp + ASM dynamic dlopen ngtcp2/gnutls/nghttp3
  真实现 (QI1/QI2 + U6a/U6b loopback); ASM static probe
- keyring (4): interp + ASM dynamic dlopen libsecret 真实现;
  ASM static probe (available=0, 操作 unsupported=8)
- tls_server ASM: S1+S2+S3 mTLS+S3c peer 渲染已真 (见上节 partial 登记)。
  tls_shaped ASM: 已真实现 (profile JSON 解析/preset/ALPN/groups/sigalgs
  塑形 hello + hello 捕获 + JA3/JA3-string/JA4 汇编 + negotiated/peer
  chain/session_blob=-1, supported=1); tls_client/shaped ASM 已支持
  1301+1302+1303 三广告可协商双路; HRR 重试
  (P-256/cookie) 双路已合入;
  已知差异: key_share 仅 x25519, TLS<=1.2 ciphers 名不校验不广告,
  cert 对双路已真 (CertificateRequest 响应: 有证书发 Certificate+CV,
  无证书/无合适 sigalg 发空 Certificate, 坏文件 -5); session/grease 回 -1

## 批次计划

1. ~~ASM tls_client 证书验证~~ 已完成
2. ~~bcrypt 原生 interp+ASM~~ 已完成
3. ~~tls_server 原生 TLS1.3 interp+ASM~~ 已完成
4. ~~tls_shaped 原生 interp+ASM~~ 已完成
5. ~~ASM http retry~~ 已完成; ~~dtls ASM 原生 1.2~~ 已完成 (B1 ctx + B2 cookie/flight/accept/read/write/close);
   tree_sitter/keyring/quic/http3 ASM dynamic dlopen 已完成 (U2-U6b)

## ocaml-sci 扩展 (非 sci 对照口径)

sa_std_tui 15 面 (supported/create/destroy/enter/leave/resize/size/
clear/invalidate/set_cell/write_text/render/flush/feed/poll_event):
sci sa_std 无此声明, 为用户令新增的内置 TUI 核心, interp+ASM
双路真实现 (raw/alt screen/键鼠 SGR 1006/单元格 diff/真彩),
supported 标志 15。不并入 1300 对照计数与上方 139 probe 清单。
ABI 见 docs/TUI.md。
