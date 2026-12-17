# tls_shaped 批次: JA3/JA4 纯函数独立模块（BEAR B 并发线第二批）

基线: `docs/STUB_CENSUS.md` tls_shaped 15 extern，声明在 sci
`sa_std/net/tls_client.sai`，语义源 `src/runtime/sa_tls_shaped.zig`
+ `src/runtime/sa_tls_shaped_ja3.zig`（只读参考，未编译/运行 sci）。
本批只备独立模块，不碰热文件（emit_asm/interp/test），不提交不推送。

## 本批交付: lib/ja3ja4.ml + lib/ja3ja4.mli

覆盖 15 项中的 3 项纯函数面（其余 12 项见下表）:
`sa_std_tls_shaped_hello_ja3` / `_hello_ja3_string` / `_hello_ja4`
的全部计算部分。`lib/dune` 无显式 modules 列表，新模块自动入
`sci` 库，无需改 dune。MD5 用 stdlib `Digest`，SHA-256 为模块内
纯 OCaml 实现，无新依赖。

接口（详见 ja3ja4.mli）:

- `Ja3ja4.parse_hello : string -> hello_info option` — sci parseHello，
  输入为捕获的 ClientHello 握手消息字节（首字节 type=1）
- `ja3_string_of_hello / ja3_of_hello / ja4_of_hello : string -> string option`
- `ja3_string_of_info / ja3_of_info / ja4_of_info` — 已解析字段版
- `md5_hex / sha256_hex / ja4_hash12` — 哈希原语（同时是
  `sa_std_net_ja3_hash` / `sa_std_net_ja4_hash12` 的核心）
- `write_out ~cap ~bytes : int * string` — sci writeOut 纯核心
- 状态码常量 status_ok/invalid/no_memory/truncated = 0/-22/-12/9

语义要点（与 sci 逐项对齐）:

- GREASE 过滤: ciphers、extension types、supported groups、
  supported versions 过滤；sigalgs、point formats **不**过滤
  （sci 原样，勿"修正"）
- 固定上限静默截断: ciphers/extensions 128、curves/sigalgs 64、
  point formats 32、supported versions 16
- 扩展可选: 压缩方法后恰好结束 -> 空扩展字段正常解析；尾部扩展
  截断 -> 停解析但保留已收集；扩展体畸形 -> 跳过该扩展不致命；
  必填字段越界或 type != 1 -> None（合入时报 -22）
- JA3: `legacy,ciphers,extensions,curves,point_formats` 十进制
  wire 顺序，空表为空字段；JA3 hash = MD5 hex 小写 32 字符
- JA4: `t<ver><d|i><cc><ec><alpn首尾>_<b>_<c>` 共 36 字符；ver 取
  supported_versions 与 legacy 的最大值映射 13/12/11/10/00；b 为
  ciphers 排序后 4-hex 逗号串的 sha256 前 12 hex（无 cipher 时
  12 个 0）；c 为 extensions 排序（排除 SNI 0 与 ALPN 16）加
  `_` + sigalgs wire 顺序的 sha256 前 12 hex（两部分皆空时
  12 个 0，仅 sigalgs 时输入以 `_` 开头）；cc/ec 为过滤后计数
  上限 99；ALPN 首/尾字符缺省 '0'；has_sni 决定 d/i
- writeOut: out_len 空 -> -22（调用方判）；先写 *out_len=全长；
  cap=0 -> 0 不写 out（长度探针）；0<cap<len -> 9 且拷贝 cap
  前缀；cap>=len -> 0 全拷贝

## 合入点（A 主线）

前置: shaped connect/start_tls 真实现时须捕获实际发出的
ClientHello 字节存入句柄表（sci 用 OpenSSL message callback 只存
首个 hello，hello_len=0 时三件套报 -22）。interp 现有 TLS1.3
client 自构 ClientHello，捕获点即发送处；profile 塑形决定字节
内容，JA3/JA4 只对捕获字节计算，永不估算。

interp（`lib/interp.ml` 现 hello_ja3/ja3_string/ja4 stub 分支，
need 3 为 out_len、need 0 为 handle）: out_len 空 -> -22；句柄
不存在或无捕获 hello 或 parse None -> -22（注意 sci 此路径
**不**清 *out_len，与现 stub 先清 0 不同，合入时改）；成功后
*out_len=全长，按 `Ja3ja4.write_out ~cap:(need 2) ~bytes` 拷贝
前缀并返回其状态（0 或 9）；out 指针空且 cap>0 -> -22（cap=0
时不判 out）。

ASM（`lib/emit_asm.ml` 现 shaped probe 块）: 需汇编版
parseHello + JA3 串构造 + JA4 构造；MD5/SHA-256 核心已有
（hash 单元），复用之。句柄表需新增 hello 缓冲槽（sci 为定长
hello_buf 截断存首个 hello）。向量用下表 hello 字节经
shaped connect 捕获路径或直接注入槽位验证。

## 测试向量（B 线已独立验证全过，21 项断言）

构造 ClientHello（147 字节，legacy 771，ciphers 含 GREASE
0x0a0a + 4865/4866/4867/49195，扩展 SNI/supported_versions
含 GREASE 0x1a1a/groups 含 GREASE/point_formats/sigalgs/
ALPN h2+http/1.1/GREASE 扩展 0x3a3a/65037）:

- ja3_string = `771,4865-4866-4867-49195,0-43-10-11-13-16-65037,29-23-24,0-1-2`
- ja3 = `dbec55717343b08422b2e47bd583829a`
- ja4 = `t13d0407h1_39e807bd56df_3f16740eecf0`（36 字符）

无扩展最小 hello（legacy 769，cipher 47）:

- ja3_string = `769,47,,,`，ja3 = `b02be259814e870a469a20ce9b2a7900`
- ja4 = `t10i010000_ba72b8082249_000000000000`

原语向量: sci tests_codec 参考 JA3 串 MD5
`ada70206e40642a3e4461f35503241d5`；sha256("")/sha256("abc")
标准向量；ja4_hash12("") = `e3b0c44298fc`。负例: type!=1、
截断、空输入 -> None；write_out cap 0/截断/足量/负 cap 四态。
期望值由 Python hashlib 独立计算核对（未运行 sci）。

独立验证方式: `ocamlc -c lib/ja3ja4.mli` + `ocamlc -c lib/ja3ja4.ml`
（-w +a-40 无警告）+ /tmp 断言程序全过。未跑 dune 全量构建，
避免与 A 主线并发构建互扰；合入时 A 主线跑全套。

## 剩余 shaped 项清单（12/15，未在本批）

| extern | 形态 | 依赖 |
|---|---|---|
| sa_std_tls_shaped_supported | 探针（现 supported=0） | 真实现后改 1 |
| sa_std_tls_shaped_connect | profile 塑形连接 | profile 解析 + TLS client + hello 捕获 |
| sa_std_tls_shaped_start_tls | fd 升级 | 同上 |
| sa_std_tls_shaped_read | 句柄读 | shaped 句柄表 |
| sa_std_tls_shaped_write | 句柄写 | shaped 句柄表 |
| sa_std_tls_shaped_close | 句柄关 | shaped 句柄表 |
| sa_std_tls_shaped_negotiated_json | buffer JSON | 协商结果 + buffer 注册 |
| sa_std_tls_shaped_peer_cert_chain_json | buffer JSON | 证书链解码（x509 面已有） |
| sa_std_tls_shaped_session_blob | buffer base64 DER | session 票据；TLS1.3 无票据时 -1 |
| sa_std_tls_shaped_buffer_data | buffer 访问器 | buffer 注册表 |
| sa_std_tls_shaped_buffer_len | buffer 访问器 | buffer 注册表 |
| sa_std_tls_shaped_buffer_free | buffer 访问器 | buffer 注册表 |

profile 语义备忘（sai 原文要点，connect 合入时照此）: preset
chrome|firefox|safari|go|default；键 alpn[]/ciphersuites/ciphers/
groups/sigalgs/min_version/max_version/ca_file/ca_pem/sni/
verify_host/cert_file+key_file（同有同无）/insecure_skip_verify
（默认 false，唯一绕过）/session（base64 DER）；ca_file 与 ca_pem
互斥 -22 且**替换**信任库；未知键拒绝；grease:true -> -1
UNSUPPORTED；扩展集/序为实现方自有（sci 为 OpenSSL 的），故
JA3/JA4 必须以捕获字节为准。状态码: 0 ok、-1 unsupported、
-5 io、-12 no memory、-22 invalid、-100 tls verify、9 truncated。

## H1 合入 (descriptor 解析/校验层)

lib/shaped_profile.ml/.mli 已合入, interp tls_shaped_cfg 改走
Shaped_profile.resolve + Effective 映射: 未知键/类型不符/未知
preset/版本串/双 CA/空 sni/半 cert/坏 session 拨号前 -22,
grease -1, cert 对与合法 session 诚实 -1, max_version<1.3 -1,
min>max -22, ca_pem 无证书 -22, ca_file 无证书/缺失 -5,
ALPN wire 总长校验, profile null+len0 = default, 纯空白 -22。
preset 展开逐字对 sci (chrome/firefox/safari/go, go 无 ALPN)。
已知 JA3 差异: TLS<=1.2 ciphers 不广告 (1303 已广告可协商),
key_share 仅 x25519 (groups 缺 x25519 时 hello 追加),
IP SNI 不发。

## ASM 合入 (profile client + hello 捕获 + JA3/JA4)

lib/emit_asm.ml: shaped profile JSON 汇编解析器 (17 键严格校验,
preset chrome/firefox/safari/go/default 展开, ALPN wire, suites/
groups/sigalgs 冒号表映射, ca_file/ca_pem 替换信任库, sni/
verify_host, insecure, grease/cert 对/session -1, 版本界校验);
connect/start_tls 走 TLS client common (动态 ClientHello: suites/
ALPN/groups/sigalgs 塑形, x25519 key_share, hello 捕获入 conn);
read/write/close 复用 client; negotiated_json (ALPN 捕获自
EncryptedExtensions); peer_cert_chain_json 复用 server 渲染;
session_blob 有效句柄 -1; supported=1。JA3/JA3-string/JA4 汇编
parseHello 镜像 lib/ja3ja4.ml (GREASE 过滤/cap 截断/write_out
四态), MD5/SHA256 复用 hash 核心。测试: test_tls_shaped mock 接
两连接, interp+ASM 同模板双跑 (chrome preset+ALPN h2+ca_file,
echo/JA3 len32/JA4 len36/negotiated len90), 319 passed。
实测 ASM JA3=14f3e1962a39f0abfb61eb0de8b3d204,
JA4=t13d0107h1_0f2cb44170f4_bb0e4a07f19e (仅广告 0x1301,
与 interp 双 suite 指纹不同, 已登记差异)。

## bun preset (2026-12-17, muse 58914/58917, lion 58925 字段)

ocaml-sci 扩展 preset（sci 无此 preset）：Bun 1.4.4 fetch /
uSockets BoringSSL 默认 ClientHello。双路（interp+ASM）同语义：

- ciphers 17 项 wire 序全广告：1301,1302,1303,c02b,c02f,c02c,
  c030,cca9,cca8,c009,c013,c00a,c014,009c,009d,002f,0035
  （TLS1.2 只广告；1303 interp 已可协商（lib/chacha.ml
  ChaCha20-Poly1305 核 + record 分发，openssl 限定套件 e2e），
  ASM 1303 已合入（原生 ChaCha20-Poly1305 核，openssl 限定套件双路 e2e））
- 扩展序：SNI?,23,65281,10,11,35,16,5,13,18,51,45,43
- groups 11ec,001d,0017,0018；key_share 双路双 share
  （11ec hybrid 1216B = ML-KEM-768 ek 1184 + 独立 x25519 32，
  其后 x25519 32；interp lib/mlkem.ml 纯 OCaml FIPS 203 核，
  ASM emit_asm.ml 原生 ML-KEM-768 核（Keccak/SHAKE/NTT/K-PKE/
  FO 解封装，含 section 7 ek 模数/dk 哈希检查双路）；
  secret = MLKEM ss || x25519 ss；bun/BoringSSL 服务端双路
  对测 echo 通，SH 选 11ec 1120B）。HRR：双路已支持重试（selected_group P-256 share 生成 +
cookie 回显 + message_hash 合成 transcript，openssl
-groups secp256r1 -ciphersuites CHACHA 强制对测双路通；
ASM shaped suites 映射 1303 不再丢弃）。
P-384/P-521/x448/ffdhe selected_group 双路诚实 -1。
- sigalgs 0403,0804,0401,0503,0805,0501,0806,0601,0807,0603,0201
- ALPN http/1.1 only；supported_versions offer 0304,0303 与 Bun
  一致（JA3/JA4 不受影响；服务端选 1.2 时诚实失败，native
  client 只做 1.3）
- JA3 无 SNI 5260242a2eb12c71995767c24569bff5；带 SNI
  1523504b38f0fae0d881d4b6554aac1b；JA4 带 SNI
  t13d1713h1_5b57614c22b0_7f527383e249（e2e 双路全文断言）
- 显式覆盖 ciphersuites 后回落映射 suites（17 广告消失）；
  覆盖 ciphers 对 bun hello 无效（硬编码广告表）


## client cert 对双路

cert_file+key_file 不再 -1: interp 经 Tls_server.create_memory
加载 (链+key match, 坏文件 -5), ASM 经 .Lsv_read_file+.Lsv_create
flags=3。握手 flight 解析 CertificateRequest (context+sigalgs),
Finished 前发 Certificate (回显 context) + CertificateVerify
(client content, 按 key kind 与 offered 交集选 sigalg:
RSA 0804/5/6、PSS 0809/a/b、EC256 0403、EC384 0503、Ed 0807);
无证书或无合适 sigalg 发空 Certificate。app secrets 仍以
CH..server Finished 为准, client Finished 覆盖 cert/CV。
python ssl CERT_OPTIONAL 双路 e2e: EC P-256 client cert 被识别,
空证书被接受为 nocert。
