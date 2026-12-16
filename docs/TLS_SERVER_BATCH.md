# tls_server 批次: 原生 TLS 1.3 server 独立模块（BEAR B 并发线）

基线: tls_server 18 extern，声明在 sci `sa_std/net/tls_server.sai`
（+ `tls_server.sal` 状态码），语义源 `src/runtime/sa_tls_server.zig`
（dlopen OpenSSL libssl3；只读参考，未编译/运行 sci）。本批只备
独立模块，不碰热文件（emit_asm/interp/test），不提交不推送。
路线按任务定版: 原生 TLS 1.3 server，不 dlopen OpenSSL，密码学
与 interp 已有 TLS client 块同源（x25519/AES-GCM/HKDF/证书签名
验证），补齐服务端签名侧（RSA-PSS/ECDSA/Ed25519 签名）。

## 本批交付: lib/tls_server.ml + lib/tls_server.mli（约 3700 行）

自包含，stdlib + Unix only，`lib/dune` 无显式 modules 列表，
新模块自动入 `sci` 库，无需改 dune、无新依赖。内容:

- PEM 解析（sci `pemBlocksToDer` 语义）+ DER/X.509 解析（subject/
  issuer/SAN/有效期/serial/SPKI/签名算法）
- 证书/私钥加载校验: PKCS#8 / PKCS#1 (`RSA PRIVATE KEY`) / SEC1
  (`EC PRIVATE KEY`)；RSA、RSA-PSS、EC P-256/P-384、Ed25519；
  叶证书与私钥匹配校验（`SSL_CTX_check_private_key` 等价）
- ClientHello 解析、套件/签名算法/ALPN 协商、ServerHello /
  EncryptedExtensions / CertificateRequest / Certificate /
  CertificateVerify / Finished 构造、key schedule
  （HKDF-SHA256/SHA384）、X25519、AES-128/256-GCM 记录层
  （含 KeyUpdate、close_notify、分片重组）
- 签名: RSA-PSS（CRT 加速，Montgomery bignum）、ECDSA P-256/P-384
  （Jacobian）、Ed25519（extended coords）
- mTLS: CertificateRequest、客户端链验证（锚点路径构建、有效期、
  RSA PKCS#1/PSS、ECDSA、Ed25519 链签名）、CertificateVerify 校验
- JSON: negotiated / peer_cert_chain / status 三件套 +
  sci 注册表式 buffer registry（句柄复用语义一致）
- 会话 API: `accept_transport`（字节传输回调，纯核心可测）与
  `accept_fd`（Unix fd 适配）、`read`/`write`/`close`、
  `negotiated_json`/`peer_cert_chain_json`/`session_verify_result`
- 纯函数面: `pem_blocks`、`parse_alpn_csv`、`select_alpn`、
  `parse_client_hello`、`negotiate_cipher`、`negotiate_sigalg`、
  `build_server_hello` 等消息构造器、`hkdf_expand_label`、
  `derive_handshake_keys`/`derive_application_keys`、
  `finished_verify_data`，及原语 `sha256/384/512`、`x25519`、
  `aes_gcm_encrypt/decrypt`（向量测试用）

状态码: 0 ok、-1 unsupported、-5 io、-12 no memory（本模块永不
返回）、-22 invalid、-100 tls verify。另 sci ctx_create 的
host-authority 权限门返回 10（PERMISSION_DENIED），由调用方在
读文件前执行，不在本模块。

## sci 语义要点（逐 extern，合入时照此接线）

通用顺序（sci 原样，勿"修正"）: out 槽为 null -> -22 且不清槽；
否则**先清零 out 槽**，再做句柄/参数校验。句柄 0 或未知 -> -22
（interp 句柄表判，模块内 ctx/session 已是有效值）。
OpenSSL 不可用时 sci 多数路径返回 -1；原生栈恒可用，
`supported` 恒 1，下表 -1 只剩版本边界排除 TLS 1.3 的 accept。

| extern | 语义要点 |
|---|---|
| supported | out null -> -22；否则 *out=1（u32），返回 0 |
| ctx_create | out 清零后: 路径 null 或 len>=4096 -> -22；两路径 fs 读权限门（任一不过 -> 10，先 cert 后 key）；文件加载失败 -> -5。**不查 key/cert 匹配、不装链**（`use_certificate_file` 只取首证），匹配推迟到 accept 失败 -5。模块 `create_files`（权限门在调用方） |
| ctx_create_memory | out 清零后: 空输入/无 CERTIFICATE 块/无 key 块/缺 END/坏 base64 -> **-22**；DER 坏/链坏/key DER 坏/不支持的 key 类型或曲线/匹配失败 -> **-5**。首证为叶、其余为链；key 按 PRIVATE KEY、RSA PRIVATE KEY、EC PRIVATE KEY 顺序取首个出现的 label 的首块。模块 `create_memory` |
| ctx_free | 句柄 0 -> 0；否则释放 ctx 及其 ALPN/mTLS 选项，0。未知句柄 interp 判 -22（sci 是裸指针 UB，勿模仿） |
| ctx_set_alpn | ctx 0 -> -22；protos null -> -22（len=0 也判）；逗号分隔、trim 空格/tab、服务端优先序；空串清 ALPN；空段（`h2,,x`/尾逗号）或段 >255 -> -22 且**旧表保留**。协商无交集 = NOACK 无 ALPN，握手继续（非 fatal） |
| ctx_require_client_cert | ctx 0 -> -22；ca_path 空 -> OS 默认锚点（模块读 /etc/ssl/certs/ca-certificates.crt 等，读不到 -5）；非空: len>=4096 -> -22，文件读不到/无证书/坏 base64 -> -5。注意 sci 此路径**无 fs 权限门**（与 ctx_create 不对称，合入时 A 定夺是否补门）。之后 accept 无已验证客户端证书 -> -100 |
| ctx_set_version_bounds | ctx 0 -> -22；值域 {0,2,3} 外 -> -22；**先应用 min 再验 max**，max 非法时 min 已生效（模块已复刻）。min>max sci 不判（OpenSSL ctrl 可能 -5），现 interp stub 判 -22，合入时二选一并注明 |
| accept | out 清零后: ctx 0 -> -22；握手/传输失败 -> -5；mTLS 要求下客户端证书缺失或链验证失败 -> -100（sai 明文；sci OpenSSL 某些路径先 -5，见偏差）。fd 所有权归调用方，失败不关 fd |
| read | out_read 清零后: ssl 0 或 buf null -> -22；cap 截断到 INT_MAX；EOF/close_notify/alert/传输错/**cap=0** -> -5 且 out_read=0（`SSL_read` 返回 0；与 tls_client 现 cap=0 返回 0 成功不同，勿混）。成功返回 <=cap 字节（可少于 cap，余量模块内缓冲） |
| write | out_written 清零后: ssl 0 -> -22；buf null -> -22（sci 此处先于 unsupported 判，与 read 顺序不对称，原生无 unsupported 故无 observable 差异）；**len=0 -> -5**；成功写全部并返回 len（sci 可部分写，返回实际数；原生全写是其超集语义） |
| close | 句柄 0 -> 0；否则发 close_notify（尽力）、释放会话、0；**不关 fd** |
| session_verify_result | out 清零（u32）后 ssl 0 -> -22；值: 已验证或未要求客户端证书 -> 0；链问题 X509_V_ERR_*（9 未生效/10 过期/20 找不到 issuer/21 叶签名）。要求且坏证的会话不存在（accept 已 -100），故活会话恒 0 为主 |
| negotiated_json | out 清零后 ssl 0 -> -22；`{"version":"TLSv1.3","cipher":"TLS_AES_128_GCM_SHA256","alpn":"h2"}`，无 ALPN 为 `""`。sci 原样插入不转义，模块做 JSON 转义（正常协议名输出一致） |
| peer_cert_chain_json | out 清零后 ssl 0 -> -22；`{"certificates":[{subject,issuer,sha256_fingerprint,common_name,san_dns,san_ip,not_before,not_after,serial_hex}]}` 叶在前。subject/issuer 为 OpenSSL spaced 形式 `CN = localhost, O = BEAR`（sci 钉死 flags 0x82031f）；指纹冒号大写 hex；san_ip IPv4 点分、其余长度为冒号大写 hex 字节串（sci 原样，含 IPv6 非标准渲染）；serial 为原始 INTEGER 内容大写 hex（含前导 00）；字段解析失败的证书在指纹后加 `"fields_parsed":false`。未请求/未呈客户端证书 -> `{"certificates":[]}` |
| status_json | out 清零；恒成功（sci 无 OpenSSL 时 supported:false 仍成功）；注册 buffer 句柄。形状 `{"module":"tls_server","backend":...,"supported":true,"protocolMachine":true}`，backend 值见偏差 |
| buffer_data/len/free | data: 无效句柄（0/越界/已释放）-> null；len: 无效 -> 0；free: 0 -> 0，越界/双释放 -> -22，活句柄 -> 0；释放槽位最低优先复用，句柄 = 槽位+1。模块 `buffer_registry` 全复刻，A 也可复用现有 probe_buffers（注意 fam 隔离） |

## 与 OpenSSL 后端的偏差（原生栈的固有限制，A 合入时确认）

1. **仅 TLS 1.3**（x25519 + AES-128/256-GCM；无 ChaCha20-Poly1305、
   无 secp256r1 key_share）。版本边界排除 1.3（max=2）时
   set 成功、accept 返回 **-1** 并发 protocol_version alert；
   TLS 1.2-only 客户端 accept -5。sci/OpenSSL 能谈 1.2 并在
   negotiated_json 报 `TLSv1.2`。
2. **无 HelloRetryRequest**: 客户端 supported_groups 含 x25519
   但 key_share 无 x25519 时 accept -5（主流客户端默认带
   x25519 share，不触发）。
3. **无 session ticket / PSK 恢复**: 不发 NewSessionTicket；
   客户端 offered PSK 时走全握手（合法）。shaped session_blob
   类需求另议。
4. mTLS 失败码: 证书缺失/链坏统一 **-100**（sai 明文）；
   sci 在 OpenSSL 硬失败路径可能先报 -5。CertificateVerify
   签名坏 -> -5（decrypt_error alert）。
5. status_json backend = `"native-ocaml"`（sci `"openssl"`，
   现 interp stub 为 openssl/false）。若外部测试钉死
   `"backend":"openssl"` 子串，A 可在接线层改回该值；
   supported 必须改 true。模块 `status_json` 返回 native 值。
6. 客户端链验证不查 basicConstraints CA 位与 EKU（路径构建 +
   签名 + 有效期）；锚点自签叶（DER 与锚点相同）视为已验证。
7. 证书名渲染覆盖常见 OID 短名（CN/O/OU/C/ST/L/GN/SN/
   serialNumber/emailAddress/DC/UID 等），未知 OID 渲染点分
   形式；转义按 RFC2253 近似。BMP/Universal 字符串转 UTF-8。
8. 密码学非常量时间（与 interp client 同姿态）: X25519 ladder
   条件交换、ECDSA nonce、RSA 指数均有秘密相关分支。
9. RSA 密钥 <2048 位模块接受（OpenSSL security level 可能在
   握手期拒绝）；PSS 盐长 = 哈希长。ECDSA 签名做 low-s 规范化。
10. read/write 的 cap/len 上限截断（INT_MAX）与负数处理在
    interp 接线层做，模块只见 int cap 与 string。

## 合入点（A 主线）

interp（`lib/interp.ml` 现 tls_server stub 群）:

- 新增句柄表: `tls_server_ctxs : (int, Tls_server.ctx) Hashtbl.t`、
  `tls_server_sessions : (int, Tls_server.session * fd) Hashtbl.t`
  （或并入现有 tls_conns 并加 variant）。句柄分配沿用现有
  fs_next 计数器即可，注意与 probe_buffers 句柄空间隔离
  （buffer 三件套按 fam="tls_server" 查 probe_buffers 的现逻辑
  可保留: negotiated/peer/status 三处把模块 JSON 串注册进
  probe_buffers 并返回句柄）。
- supported 分支（现与 quic/dtls/http2 共用写 0）: tls_server
  单独写 u32 1。status_json 文本换模块 `status_json ()`
  （backend 值按偏差 5 定夺）。
- ctx_create: out 槽（need 4）null -> -22；清零；路径 len>=4096
  或指针 null -> -22；权限门（若 interp 有 policy 层）-> 10；
  `Tls_server.create_files` 结果映射，成功存表写句柄。
- ctx_create_memory: 同上读 cert/key 字节串后 `create_memory`。
- ctx_free/close: 句柄 0 -> 0；未知 -> -22（现 stub 非零返回
  -1，合入时改）；close 调 `Tls_server.close` 后由 interp 关 fd
  并删表。ctx_free 只删表（模块 ctx 无外部资源）。
- accept: out（need 2）清零；ctx 未知 -> -22；fd 取 need 1；
  `accept_fd ctx fd ~rng:Tls_server.random_bytes`；失败原样返回
  错误码且**不关 fd**（调用方所有）；成功存会话表。
- read/write: out 槽清零；句柄未知/buf null -> -22；cap/len
  负数 -> -22（接线层）；`read ~cap`/`write` 结果映射，
  成功写 out 长度。注意 cap=0/len=0 模块返回 -5（sci 语义）。
- set_alpn/require_client_cert/set_version_bounds: ctx 未知
  -> -22；require 的 ca_path 空 -> `~ca_pem:None`，非空读文件
  内容传入（读不到 -> -5；权限门是否补见上表）。
  set_version_bounds 现 stub 的 min>max -22 若保留，须在调
  模块前判（模块按 sci 部分应用语义，不判 min>max）。
- negotiated/peer/session_verify_result: out 清零；句柄未知
  -> -22；JSON 串注册 probe_buffers（fam tls_server）；
  verify_result 写 u32。

ASM（`lib/emit_asm.ml`）: 本批不含汇编实现。原生栈全量移植
（bignum Montgomery、SHA-256/384、AES-GCM、X25519、ECDSA/
Ed25519/RSA-PSS、X.509）是独立大批次；在此之前 ASM 侧维持
现 probe 语义（supported=0、构造 -1）与 sci 无 OpenSSL 主机
一致。向量可用本批互通脚本的证书与下表断言复验。

## 验证（B 线已独立验证全过）

独立编译（不跑 dune，避免与 A 主线并发构建互扰）:
`ocamlc -c tls_server.mli/.ml` 通过（仅 fragile-match 类
warning 4 四处）；`ocamlopt` native 构建测试程序。

单元断言 51 项全过（/tmp 程序，未入仓）: sha256/384/512 标准
向量、X25519 RFC 7748 Alice 向量、AES-128-GCM 零向量
（openssl ECB + Python GHASH 双算核对）、HKDF-Expand-Label
与 Python hmac 独立计算一致、ALPN 解析/选择（含空段拒绝、
服务端优先）、PEM 三种失败、buffer 注册表复用/双释放、
negotiated/status JSON 形状、create_memory 矩阵（RSA PKCS#8/
传统、EC SEC1、链、mismatch -5、无证/空/无 key -22、垃圾 DER
-5）、create_files（mismatch 推迟、缺文件 -5、长路径 -22）、
version bounds 部分应用、peer JSON（subject spaced 形式、
SAN、指纹/serial 形状）、ServerHello 形状。

Python `ssl`（OpenSSL 3.0.13）客户端互通 14 例全过，证书均
openssl CLI 生成、客户端做完整链验证（非 insecure）:

| 例 | 结果 |
|---|---|
| RSA-2048 + ALPN h2（服务端优先于客户端序） | TLSv1.3 AES-128-GCM, alpn=h2, echo 通 |
| AES-256-GCM/SHA-384（openssl s_client -ciphersuites 钉套件） | negotiated cipher 正确, 握手通 |
| EC P-256 / P-384 / Ed25519 / RSA-PSS 证书 | 全部握手+echo 通 |
| ALPN 无交集 | 无 ALPN 继续握手（NOACK 语义） |
| 100KB payload（多记录分片） | 完整 echo |
| 链证书 leaf+CA（create_memory 链） | 客户端以 CA 验证通过 |
| mTLS 正常客户端证书 | accept 通, verify=0, peer JSON 含 CN = client1 |
| mTLS 无证书 | accept -100, 客户端收 certificate_required alert |
| mTLS 异 CA 证书 | accept -100, 客户端收 unknown_ca alert |
| max_version=2 | accept -1, 客户端收 protocol_version alert |
| TLS 1.2-only 客户端 | accept -5, protocol_version alert |

性能（native，loopback，含客户端往返）: accept 全握手
EC P-256 约 0.010s、Ed25519 0.012s、RSA-2048 0.027s、
EC P-384 0.018-0.035s、mTLS RSA 0.034s。字节码 RSA 约 1.3s
（Montgomery CRT 已启用；interp 若以字节码跑需注意）。

未验证项: RSA-3072/4096（代码路径同 2048，CRT 分片随模长）、
客户端 KeyUpdate（已实现，未触发）、分片 ClientHello（重组
已实现，python 不分片）、IPv6 SAN 渲染、过期客户端证书的
verify 码 10（路径已实现）。合入时 A 主线跑全套回归并可按
上表补例。
