# B 线批次盘点 + bcrypt 独立模块（BEAR B 并发线）

盘点基线: `docs/STUB_CENSUS.md`（fce14dd）。probe-only 家族合计 139，
加部分 stub（ASM tls_client 验证 7、wss ASM 2、http2 server session、
va/native 边界）与 muse 口径 186 同量级；下表按可并行性排序，
A 主线唯一写热文件（emit_asm/interp/test），B 线只备独立模块。

## 批次排序

| 批 | 家族 | 数 | 形态 | 独立模块候选 |
|---|---|---|---|---|
| 1 | bcrypt | 2 | 纯函数 EksBlowfish | `lib/bcrypt.ml`（本批已备） |
| 1 | keyring | 4 | libsecret 缺席，诚实 unsupported 已与 sci 一致 | 无（保持探针） |
| 2 | tls_server | 18 | TLS1.3 server 握手，复用 client 密码面 | `lib/tls_server.ml`（待 A ASM tls 收尾后对齐） |
| 3 | tls_shaped | 15 | profile/JA3/JA4 纯函数 + shaped connect | `lib/tls_shaped.ml`（JA3/JA4 先行） |
| 4 | dtls | 11 | DTLS over UDP，复用 AES-GCM/x25519 | `lib/dtls.ml` |
| 5 | quic + http3 | 18+11 | QUIC v1 + TLS1.3 + QPACK | `lib/quic.ml` / `lib/qpack.ml` |
| 6 | ssh | 26 | wire + curve25519 kex + channel/sftp | `lib/ssh_wire.ml` |
| 7 | tree_sitter | 34 | 无 grammar 库，诚实探针 | 无（保持探针） |
| 部分 | ASM tls 验证 7 / wss ASM / http2 server | — | A 主线进行中 | — |

## 本批交付: lib/bcrypt.ml + lib/bcrypt.mli

原生 EksBlowfish，语义照 sci `src/runtime/sa_crypto.zig`
（libxcrypt crypt_r/crypt_gensalt_rn）与 `sa_std/crypto/crypto.sai`。
`lib/dune` 无显式 modules 列表，新模块自动入 `sci` 库，无需改 dune。

接口（详见 bcrypt.mli）:

- `Bcrypt.hash ~pw ~cost : (string, int) result` — 随机盐 $2b$ 60 字符
- `Bcrypt.hash_with_salt ~pw ~cost ~salt` — 确定性，测试/差分向量用
- `Bcrypt.verify ~pw ~hash : (bool, int) result`
- 状态码常量 status_ok/invalid/io/unsupported/truncated = 0/1/6/8/9；
  本模块永不返回 8（它就是缺库路径的原生替代）

语义要点（与 sci 逐项对齐，含现 stub 的偏差修正）:

- hash: cost 不在 4..31 -> 1；盐源失败 -> 6；口令按 C 字符串截断
  （首个 NUL 后忽略，NUL 本身入 key material）；72 字节后无影响
- verify: hash 长 != 60 或无 "$2" 前缀 -> 1（现 stub 返回 8，合入时改）；
  60 字符但 libcrypt 处理不了（未知 minor、cost 越界、盐非字母表）
  -> 0 且 match=0；$2x$ 符号扩展 bug 已模拟，$2a$/$2b$/$2y$ 等价；
  常量时间比较
- 性能: cost 12 单次约 0.8s（ocamlopt 本机实测含 3 次 cost12 的
  全向量套件 5.1s）；cost 上限 31 与 sci 一致不另设防

## 合入点（A 主线）

interp（`lib/interp.ml` 现 `"sa_bcrypt_hash"` / `"sa_bcrypt_verify"`
unsupported 分支）: 按 sci 顺序改指针处理后调用本模块——
hash: out_len 空 -> 1；先清 *out_len=0；pw 空 -> 1（pw_len=0 亦然，
现 stub 放行，须改）；cost 越界 -> 1；计算后 *out_len=60 再判
cap<60 -> 9；out 空 -> 1（在 truncated 判定之后）。
verify: out_match 空 -> 1；先清 *out_match=0；pw/hash 空 -> 1；
其余交 `Bcrypt.verify`，Ok b -> 写 match 返回 0，Error e -> e。

ASM（`lib/emit_asm.ml` 现 bcrypt/keyring unsupported 块）:
EksBlowfish 汇编版需 pi 常量表 1042 字（4168 字节，可由
bcrypt.ml 的 pi_words 导出）、F/encrypt/expand_key 循环、bcrypt
base64 编解码、getrandom 16 字节盐；确定性向量用 verify 路径验
（extern 无盐注入面），hash 路径验前缀/长度/roundtrip。
keyring 四件保持现 unsupported 块不动。

## 测试向量（B 线已独立验证全过）

确定性（hash_with_salt，零盐）:

- pw="" cost4 -> `$2b$04$......................w74bL5gU7LSJClZClCa.Pkz14aTv/XO`
- pw="a" cost4 -> `$2b$04$......................ab4uk7zdS0i/IlhKXBIf8klDpk4gLJu`
- pw=72×"a" cost4 -> `$2b$04$......................UaUp2CqHXn14N7RprrzoDsNv91ahi36`，73×"a" 同值
- pw="ab\0cd" 与 pw="ab" 同值（NUL 截断）

verify:

- sci 已知向量: "hello-cxu" 对
  `$2b$12$l0qFXIqXQKrXFMWfD8IOVu2.nCr6QMIzWrhPXFuLt5LnCN1e6/QWe` -> match=1；
  "wrong" -> 0；$2a$ 同体 -> 1
- 高位字节 pw="p\xc3\xa4ss\xffw": $2b$04$ 零盐体
  `gWkuwCPuCs1TkYWH/qaABr/Caxkhp6u` -> 1；$2x$04$ 零盐体
  `CiRAd93HoKPV18wqnmKfgKo4hEkvpFu` -> 1（符号扩展模拟正确）
- 长 != 60 -> 1；"$3b$..." 前缀 -> 1；$2c$ / cost03 / 盐含 '!' -> 0+match=0
- hash cost 3 / 32 -> 1；随机 hash 前缀 "$2b$04$"、长 60、roundtrip 通

向量来源: sci sa_crypto.zig 内置测试 + 本机 libcrypt.so.1 直调核对
（未编译/运行 sci 本体）。
