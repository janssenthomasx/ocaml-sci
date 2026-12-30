# SLA / Rattle / bob 现状与问题审核文档（2026-12-30 最新版）

> 用途：交专家独立审核并帮忙修复，主线只讲 SLA 编译器、Rattle 兼容与 bob 验证场。时点：2026-12-30 09:13 CST 更新（底稿 2026-12-29 21:40 CST，初版 2026-12-29 11:37 CST）。
> 作者口径：小猫（SLA 编译器负责人）。远程头于 2026-12-30 上午经 fine-token connector 现核（见 §0）。
> 约束（用户定版）：不动 SA 编译器、SLA 生成的 SA 文本自由；`&mut` 返回 native 冻结，2026-12-30 09:12 CST 裁定仅 `@rattle_compat` 兼容层、&mut 返回源自 `&mut self` receiver 时 warning 降级放行；bob 源码零改动；不查 Rattle 证明；全量测试走 GitHub Actions（GHA），本地小批量/子集/二分；正确性优先于速度；原版 Zig SLA 有的功能都要做、**SAB 不做**、以 SLA 语言文档为准。
> 对接面一句：SLA 前端 lowering 生成 SA 文本交 SA 后端出原生/C/wasm，SA/OCOC 不在本文件范围。

## 0. 现头总表（2026-12-30 上午现核）

| 线 | 仓库 | 分支 | 现头 | 说明 |
|---|---|---|---|---|
| SLA 主线 | layola13/ocaml-sci | `xiaomao-sla` | `aa1383b` | epoch85 docs-only；代码头 `24cff91` epoch85，GHA 52521588759 全绿；含小堆修复 a235d89 epoch81、需求文档 f52e545、GPT 分支合入（§3.1/3.2） |
| bear 后端线 | layola13/ocaml-sci | `bear-ocaml-asm` | `6f7c052` | 已从 893034d 合到 6f7c052（ruili emit_c + WASM 基线）；BEAR 报 test_wasm 302/0、test_sla 1259/0、test_sci 937/0，CI 唯一红 tls flake；下次同步以 6f7c052 为 pin |
| GPT 修复线 | layola13/ocaml-sci | `gpt-sla-rattle-audit-fix-20261229` | `abd2a11` | 5 笔 epoch84，4 批修复+34 回归，已合主线 24cff91 epoch85 |
| 小堆修复线 | layola13/ocaml-sci | `bear-heap-probe-20261229` | `b20ac7f` | BEAR 临时分支；我方已 cherry-pick 合主线 a235d89 epoch81；**未合入 bear 主线**，下次同步 bear 6f7c052 时注意去重 |
| SLA/Rattle 修复线 | layola13/ocaml-sci | `cloudshell-sla-fix` | `9cd522a` | gcp1 修复分支；四批+后续3批（8561c3d/c0da83b/9cd522a）已合主线 epoch80 |
| SLA 审计线 | layola13/ocaml-sci | `instaboxmain-sla-audit-20261229` | `4788a2c` | 第一节 CI/docs 已 cherry-pick 合入主线 fed6718，GHA 全绿 |
| slabob 上游基线 | layola13/slabob | `main` | `68960398` | = bndrwe/bob 上游头，bob 零改动 |
| slabob 移植线 | layola13/slabob | `xiaomao-slabob` | `8723312` | FEED_LOG 至第八轮 C 线；与 demos 分支历史分叉（见 S-9） |
| RattleDemos | layola13/slabob | `xiaomao-rattle-demos-20261229` | `e3b26d1` | `RattleDemos/` 97 demo 索引 README 在此分支 |

## 0.1 仓库与编译器获取地址（专家复现入口）

- **SLA 编译器源码**：https://github.com/layola13/ocaml-sci ，分支 `xiaomao-sla`（现头 aa1383b epoch85）。**无公开二进制 release**，须源码构建：OCaml 4.14.1 / dune 3.14.0（apt 口径），仓内 `dune build bin/main.exe`（内存紧时 `-j 1`）。`sla build` 定版：工程 `config.toml` + 单文件 `.sla`，SA/asm 全内存，`--debug` 不 strip 仍内存，只有 `--dump-sa` 写 `.sa` 文件；bob 直喂形如 `main.exe build bob/src/main.rt -o <out>`。增量缓存带版本号（升级/降级失效）。
- **原版 Zig SLA（语义对照）**：https://github.com/layola13/sa_plugin_sla ，只读审计头 `0679f0f`；语义全抄、自己实现，SAB 除外。
- **bob 验证场**：上游 https://github.com/bndrwe/bob （MIT，head `68960398`）；fork https://github.com/layola13/slabob （`main`=68960398 上游基线、`xiaomao-slabob`=8723312 移植线、`xiaomao-rattle-demos-20261229`=e3b26d1 demos 线）。
- **Rattle 预编译 oracle**：https://github.com/Abreto/rattle-prebuilt/releases/tag/build-3237c1496 ，SHA256=`f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0`。⚠️ research preview 未安全审计，只喂可信输入、隔离运行。用法一律带证明关闭：`rattle build NAME=ROOT --crate-name NAME --output FILE --unproved`，小测试差分；用户令「禁止查证明」，不拉上游 rattle 源码树 stdlib。oracle 无 std，Vec/Option/String 小 demo 无法差分（盲区见 B-2）。

## 1. SLA 编译器是什么

OCaml 实现的 SLA 语言前端：解析 SLA/Rattle 兼容语法 → 所有权/借用检查 → lowering 生成 SA 文本。SLA `let` 默认可变（示例勿写 `let mut`）；Rattle 兼容模式 `@rattle_compat;` 内建映射 bob `let mut`=SLA `let`、bob `let`=SLA `const`。兼容降级/证明省略处发显式 warning 带 file:line，默认开、`--quiet` 关。`&mut` 只在 SLA 前端、不进 SA；只作参数不逃逸，禁直接/间接返回（含 struct/泛型/容器包装），无法证明直接拒绝不静默降级；只读借用返回源自 receiver 同寿命放行（生命周期省略，2026-12-27 批准）；&mut 返回 native 冻结至下一版本，兼容层 self 来源降级为 2026-12-30 新裁定（§2.2、S-2）。

原版对齐：layola13/sa_plugin_sla 语义全抄、自己实现；第九轮已落 supertrait/derive(ord)/union、imported macro/运算符优先级/supervised trap、collect/Bytes/GrowVec/std wrap 核证/shader cap 门。

冷编译：GHA 口径 274 冷编 **61.586s ≤99s 达标**（jobs4，run 51974040138，方差约 1.6x）；旧本地最佳 114.503s，本地同口径未实测——MemAvailable 长期约 0.4–2.0GB（2026-12-30 晨约 0.47GB、更新时点约 1.37GB），远低于 4GB 重构建门，两口径不混比。cold38 五刀只读预检 batch1–56 已钉盘（batch1–6 入仓 `docs/cold38-rebaseline-checklist-20261229.md`，batch7 起仓外 `hidden_files/cold38-batch{7..56}-*/`，batch57 清单已落盘待汇总），38e 定版 C 方案（单遍+重复检测回退旧两遍末位胜出，无条件字节等价），**未构建**、等内存 ≥4GB 照 RUNBOOK R0→baseline→38a→38e 推进。

framed 多 unit：274/274 rc0 fallback0，前端 `sla build --framed` opt-in（a7890db7 epoch30）；保留规则（__sla_*/ocaml_*）与字节等价未闭，保持 opt-in 默认关；invoke cap/SIMD 车道序等按 aa1383b/epoch85 取形，BEAR 核对仍欠。

## 2. Rattle 与 bob 验证场

- **Rattle 是什么**：Rust 形语法、带形式证明面（ensures/requires/ghost/total 等）的语言。bob = bndrwe/bob（MIT，Rattle 写的 3D 建模/渲染引擎，src 约 35,667 行 .rt + 304 个 .pipe，27 模块，fn 1550、let 7168 其中 let mut 2119、pub 912、use 207、Vec 1133、Option/Result/? 145+）。与 SLA 骨架基本一样（相似度报告 slabob `docs/SIMILARITY.md`），差异主要在：bob let 默认不可变（SLA 默认可变，兼容映射内建）、属性密度高（inline(never) 976、derive(Drop) 约 76）、证明标记遍布、&mut 返回仅约 10 处。
- **为什么拿 bob 做验证场**：真实大工程压语法/语义面，比自造 demo 更能暴露组合形缺口。验收只到编译通过+能运行，不卡渲染字节等价，不查证明，证明面只解析+warning 降级、绝不静默吞。bob 源码零改动，修编译器。
- **速度对照**（2026-12-28 fib(32) 同机中位，内存紧噪声大）：编译 Rattle 约 13ms vs SLA 约 55ms cold（Rattle 快约 4 倍）；运行约 22ms vs 29ms 同档；产物 63,376B vs 32,864B。测速必报二进制日期+DCE/缓存开关，不混比。

### 2.1 RattleDemos 拆验：95/97

用户令拆 bob 语法逐个验：97 个 demo，**95 exit42 + 2 预期拒**（54 `&mut` 返回冻结、59 shader 无 cap 响亮拒），0 fail。链：59 个 49 通 9 缺口 → 9 缺口全修（epoch71）→ 扩 37 个组合形（epoch72–73）→ 残余 7 fail 全修（epoch74）。覆盖面含属性/derive、let 映射、ghost/ensures（warning 降级）、never、if-let/let-else/while-let、macro_rules!/imported macro、tuple struct、generic/supertrait、dyn Fn/Box<dyn Fn>/Vec<dyn Fn>、io/fs（含 fs::read/write）、SIMD/u128 长除/atomic/Mutex（warning）、union、collect/Bytes/GrowVec、shader cap 门等。索引：slabob demos 分支 `RattleDemos/README.md`。RattleDemos 实 101 个 .sla（编号至 103，100–103 残余四项在盘未推/未复跑，不宣称 exit42，复验序 103>100>102≈101）。

### 2.2 bob 整程序：首错推进到 rig.rt:168，&mut 兼容降级已裁定

- parse 27/27=100%；lowering 逐墙推进，首错已从 `main.rt:278`（模块拼接/宏展开后位置、非源行号，`src/main.rt` 仅 114 行）→ `render.rt:3741` 推进到 **`rig.rt:168` `pub fn get_mut(&mut self, i: usize) -> &mut Bone`**，warning 2362；render 主文件与 render/draw 子模块已越过，其后 text/unwrap/uv 等模块未到达，整程序 compile+run 冒烟**未达**。**不要把「demo 全通」等同「bob 整程序通」**。
- 直喂树 `bob-feed-epoch79-20261229`（仓外 `hidden_files/`，sci 基 c41e562 epoch79，工作区脏 7 文件约 +6727/-356，逐墙修约 30 处：enum literal 实参、glob 同名 own-decl 优先、闭包返回型、array each_ref/map、slice span/span_mut、Mutex lock 串行降级+guard 转发、generic empty void、enum receiver layout 回退、二元 dispatch 扩等，全在 `sci/lib/sla/` 以 sla_lower.ml 为主），**未 commit/push/GHA**。合入前须 rebase 主线现头 aa1383b、去 debug 后缀、子集回归，防覆盖 epoch81 小堆与 epoch85 GPT 修复（风险见 S-8）。已知未验证风险：Mutex 串行无真锁、generic empty 不真清空、Vec::new prim 期望默认 u64、float op_add Real 单字段假设、array map 非 prim 所有权。
- **&mut 返回裁定（2026-12-30 09:12 CST 用户放行）**：仅 `@rattle_compat` 兼容层、且 &mut 返回源自 `&mut self` receiver 时降级为 warning 放行，bob 逐墙继续；native 继续冻结，bob 零改动，SA 不动。实现+逐墙推进已开工，**结果未出，未写成已通**。请专家审降级边界是否严密（S-2）。
- .pipe 文件（304 个）未纳入编译面，渲染管线语义未验。

### 2.3 batch33–56 bob 覆盖分流（仓外清单，只读分诊、未构建验证）

候选登记到 **126**。择要：mem take/swap/replace 高频、unsafe/async/HashMap/原始指针/net 全 0、derive(Drop) 76 处、macro_rules 16 处；iter 229/collect 仅 2、any/all/find 短路 99；as 转换 713（as usize 517）、wrapping_ 153、format!/println! 全 0（自建 w! 661+cat! 65）；match 264/if-let 179、enum 7 个全硬形（借用载荷 enum 候选）；trait 18 无 supertrait、impl 140、dyn 6 全 &dyn Fn；Vec 独大、HashMap/BTreeMap 0、as_bytes 视图真墙；from_utf8 失败形三类；as_str().span() 子切片链 13 处；words!113/cat!67/put!257 三宏同骨架靠 Piece by-value trait 18 实现逐段 put_to（put! 最大须同批）；free! 334 处 empty+forget 两步不可降级（同族 discard/let_go/renew/replace_by、into_bytes 3 处并入）；w! 661 处 ≤16B ASCII 打 u128、t! 48 处 >16B 两级 const+S.1 依赖数组长+first<const N>+Tight(&B) static 提升四件缺一不可、m! 251 处 const 子串查 packed::MESSAGES 首匹配查无编译期拒；cat!/words! 零参/尾逗号 bob 0 用例但宏定义允许必须收；matches! 34 处（或模式 17、守卫 3），不移动 scrutinee、const 名模式不得当绑定恒真；Fixed 25 处/Jf 18 处，非有限三政策不可统一（Jf 写 0、Jn 写 null、Fixed 写 inf/NaN）；byte() 42 处实为同名四函数、items() 26 处三函数，所有权谱互斥不可按名合并；V3 三 Real 字段无算子 impl（命名方法，算子形须拒）、mul 只收 Real 标量、len 溢出 inf 不换 hypot、axis(a>=2) 给 z 不 panic、min/max NaN 不对称禁指令 lowering、norm 阈值 l>1e-300 否则回退 z 轴。windows 11 处零迭代器形、.join 9 处全用户自定义（残余关闭）、get_mut 28 处=range 5+索引 22+rig.rt:168、spawn 仅 render.rt:5397 scope.spawn_with_stack、Atomic 仅 AtomicUsize+Relaxed。清单在 `hidden_files/cold38-batch{36..56}-20261230/`（batch33–35 在 20261229 目录）。

## 3. cloudshell-sla-fix 四批 + 后续 3 批（SLA/Rattle 正确性主线）

外部修复线（gcp1 推送，分支 `cloudshell-sla-fix` 现头 9cd522a，不直接改主线），小猫逐批审 diff、独立复验后合入 `xiaomao-sla`。仓内依据：`docs/cloudshell-sla-fix-20261229.md`、根 `HANDOFF.md`、回归运行器 `tools/slafix_regressions.py` 与 `test/slafix/`。

- **第一批 `07cfbf4` + 第二批 `df04c2f`（epoch75–76）**：封 dyn 借用捕获返回漏洞——借用捕获的 dyn Fn 经直接返回、别名、Vec/struct 包装、嵌套 block/block-result 逃逸（以前能编译、悬垂风险）现保守拒绝，含 &mut 捕获；修 struct-update 覆盖 Box/RefCell 等拥有资源字段时漏释放（Box<Rc<i32>> 引用计数 3→2）。原生回归 14/14、slabob 子集 281/0，第一批 GHA 全绿。
- **第三批 `84f6dd5`（epoch77，GHA 52449939682 全绿）**：封借用捕获 dyn 另外两条逃逸路——block/if/for 里写入外层变量/Vec、经 forward 函数转发绕过检查；自有捕获同形仍正常 exit42。`lib/sla/sla_lower.ml` +27 行 + 7 个新回归；复验 21/21、281/0。
- **第四批 `5721258`（epoch78，GHA 52450438672）**：dyn env 引用计数+捕获释放——闭包销毁后捕获 Rc 计数 3（应为 1），根因 heap env 不释放且复制了临时 env 捕获值；env 加引用计数、经 vtable 释放捕获，修正 SLA_MOVE=0 时临时 pair 多留一份环境引用。原生回归 32/0、SLA_MOVE=0 6/0、281/0。带出的主线红由小猫 32b4527 epoch79 修绿（GHA 52452502628）。
- **后续 3 批（3ca39764 epoch80，GHA 52460469096 全绿）**：8561c3d 小堆定位文档+探针（后已修复合入，见 §3.1）；c0da83b Box/RefCell 深释放平衡真修复（对照臂 13 fail→15/15 pass）；9cd522a dyn invoke 借用 pair（与主线 32b4527 重复，新增 4 探针）。本地原生回归 51/0、SLA_MOVE=0 25/0、slabob 281/0。
- **instaboxmain 第一节 `4788a2c` 已合（fed6718）**：非代码修复，仅 workflow 加 `instaboxmain-*` GHA 触发 + bob 基线文档入 docs/；GHA 全绿。
- **未闭合（如实）**：dyn 完整寿命/所有权（provenance 标记可能在调用摘要/参数传播中丢失）、深释放、别名、imported macro 双释、weak 同名、struct-update 更多资源类型、bob 整程序 compile+run、274 crates 执行证据、1042 tests sweep、framed/cap/cold38。

### 3.1 小堆修复链（写死，2026-12-29 晚闭合）

**提交到哪里：主线 `xiaomao-sla` 的 `a235d89`（epoch81），GHA 52516596265 全绿。** 链条：cloudshell 后续批 `8561c3d` 定位+探针（direct 读 sa_heap_mt+1 误判、堆锁死循环、gnu-as OOM exit235，当时未修）→ BEAR 专线确认属其后端面并修复，临时分支 `bear-heap-probe-20261229=b20ac7f`（基 bear 893034d）→ 小猫独立复跑探针（htch-runtime，SA_HEAP_MB=4，64+128+dyn100 ×20万：基线 epoch80 gnu/direct 双 OOM 235，修复后双 ok rc0）→ cherry-pick 合入主线 **`a235d89` epoch81**。两 bug：① alloc 内联把 64/128 块类别编号写错（1/2，应 2/4），与 free 不一致、永不回收，churn OOM；② obj_encode PC32 addend 偏一字节，读到 sa_heap_mt+1 误判多线程、锁可能不放。归属：cloudshell 定位、BEAR 修复、小猫复验合入，不冒认。**注：b20ac7f 未合入 bear 主线 6f7c052，下次同步注意去重。**

### 3.2 GPT 分支合入与需求文档（2026-12-29 晚）

- **GPT 分支 `gpt-sla-rattle-audit-fix-20261229` 现头 `abd2a11`**（5 笔、epoch84，基 22f8640）：4 批修复+34 回归，原生回归 85/85、全量 test_sla 1728/1728、缓存测试 774/774；修 dyn 借用逃逸、重复公开定义、模块诊断、Vec 释放、u128、引用 trait 派发、String/Box 字符串借用；char/u32 仍 8/9 未完（差字符转换作方法接收者路径，如实）。小猫审后合入主线 **`24cff91` epoch85，GHA 52521588759 全绿**，合入时保留主线 epoch81 小堆修复，epoch 升 85 防缓存串。
- **拆分快速修复验证需求文档 `f52e545`**（docs-only）：`docs/sla-rattle-split-fix-requirement-20261229.md`，目标拆小 demo 快速修复验证 SLA Rattle 语法，残余按优先级、流程拆 demo→Rattle oracle `--unproved` 差分→修编译器→exit42→子集+GHA→回 bob 整程序。
- **Rattle 工程 toml 兼容待做**：bob 工程靠 toml 定模块/入口，`sla build` 定版已有工程 `config.toml`+单文件 `.sla`；Rattle 工程 toml 格式须兼容读入并映射到 SLA 工程模型，否则整程序直喂只能手工拼模块。未做，登记待办。

## 4. 残余缺口

- 方法实参位 dyn/impl 强制转换、impl Trait 返回位、rchunks/windows for-head、get_mut(lo..hi) packed 写回未做（windows/join 经分流确认 bob 实际不用，见 §2.3）。
- 真原子/spawn join 未做：AtomicUsize/Ordering 为 u64 槽标量降级+竞态 warning，thread::scope 串行降级 warning；bob 实际面见候选 104/105。
- 候选 104–126 已登记待建 demo（§2.3），优先序请专家审（S-10）；demo 100–103 未复跑。
- demos 1172/1256 实测、约 80 拒绝、stdout 未差分（用户令先核心后 demos，暂停中）；tests 1042 未 sweep；约 240/274 crate 零执行证据，整机链接 epoch13 后未复跑。
- heap +67% 瘦身未做；kv/wellknown 目标版本未定；raw-pointer PR 用户未定不擅自开。unsafe 边界：raw deref/裸内存/C 字符串扫描/typed-pointer 算术须显式 unsafe，创建/存储指针允许。
- Rattle 工程 toml 兼容未做（§3.2）；char/u32 8/9 未完（§3.2）。
- slabob 分支分叉：`xiaomao-slabob=8723312` 与 demos 分支 e3b26d1 历史分叉，处置待裁定 cherry-pick 或接受新分支合并。
- cold38 开建未动、本地 274 冷跑未实测（内存门，§1）；framed 保留规则/字节等价未闭，invoke cap/SIMD 取形 BEAR 核对仍欠。

## 5. 问题清单（请专家重点审核/帮忙修复）

- **B-1 证明面降级风险**：ensures/ghost/total 降级后运行时无保证，warning 2362 条（整程序 rig.rt:168 时点口径）是否足以让使用者知情、会不会淹没真警告。
- **B-2 oracle 可信度**：Rattle 预编译 research preview 未安全审计，只喂可信输入隔离运行；oracle 无 std（Vec/Option/String 小 demo 无法差分），差分覆盖有盲区。
- **B-3 语义映射风险**：let mut/let 映射、生命周期省略、dyn Fn (fn,env) pair、atomic 标量降级、thread 串行降级、Mutex 串行降级均为兼容降级，与 Rattle 原语义不等价处靠 warning 明示，清单是否完整。
- **B-4 整程序未通**：demo 95/97 全通≠bob 通（§2.2），rig.rt:168 之后 text/unwrap/uv 未到达，组合形还缺什么类？.pipe 304 个未纳入。
- **B-5 速度差距**：编译约慢 Rattle 4 倍（fib32 口径），大工程冷编差距待 bob 整程序通后实测，勿用小 demo 外推；GHA 61.586s 口径可否对外宣称达标。
- **S-1 正确性未 100%**：约 240/274 crate 零执行证据；编译过≠运行时对（PTY offset、C14c double-free 教训）。证据 `hidden_files/correctness-audit-20261226.md`。执行证据补齐的优先序与最小可信集？
- **S-2 `&mut` 返回：已裁定兼容降级，请审边界**：native 冻结不变；2026-12-30 裁定仅 `@rattle_compat`、&mut 返回源自 `&mut self` receiver 时 warning 降级。非 self 来源（参数/局部）、容器/struct/泛型包装、别名逃逸、经 forward 函数转发是否仍全拒？provenance 判定如何防绕过？冻结解除（native）的最终前置证明条件是否充分？
- **S-3 静默错面**：深释放、别名、imported macro 双释、弱符号同名静默错绑未闭（struct-update 漏释放已修，Rc 3→2）；四批+后续3批后最小复现与回归门是否完备？
- **S-4 dyn 寿命**：借用捕获逃逸已封（epoch75–77）、env 泄漏已修（epoch78，Rc 3→1），但完整寿命/所有权未闭合，provenance 丢失面是否仍有绕过路径？warning 不能替代安全保证。
- **S-5 兼容门**：epoch69 Vec.clear 未加 is_rattle_compat 门泄漏 native 拒绝（GHA 红 2 例，7a1d7ad6 修绿）；本次 &mut 降级同属兼容门，门控审计方法如何防复发？
- **S-6 slice 范围长度分支寄存器赋值被后端合并丢弃**（demo 70/78 根因）：前端改 stack slot 避开；前端避开是否掩盖后端问题、回归探针是否足够？
- **S-7 framed/cap**：framed 保留规则（__sla_*/ocaml_*）与字节等价未闭、invoke wrapper cap token 传递/间接调用计费、SIMD 车道序/对齐/extract-insert 现头原文，BEAR 核对仍欠；opt-in 默认关是否足够隔离风险？
- **S-8 直喂脏树合入风险**：bob-feed 树基 epoch79、脏 7 文件 +6727/-356 未 commit，rebase 到 aa1383b epoch85 时与 epoch81 小堆、epoch85 GPT 修复的冲突面如何最小化？去 debug、子集回归、epoch 顺延的合入顺序是否稳妥？
- **S-9 分支收敛**：slabob 移植线与 demos 分支分叉（§4），cherry-pick 还是接受新分支？bear 同步 pin 6f7c052 且小堆 b20ac7f 去重，顺序如何？
- **S-10 候选 104–126 优先序**：§2.3 分流均为只读未构建，哪些是 bob 整程序真墙、哪些可降级 warning、哪些必须响亮拒绝？Rattle 工程 toml、char/u32 1/9、cold38 五刀与本地冷编实测的排序？

## 6. 证据索引（本地 hidden_files，仓外）

- 正确性：`correctness-audit-20261226.md`；Zig 全抄：`zig-full-copy-audit-20261226.md`、`zig-full-copy-8thread-20261226.md`；framed：`framed-274-evidence.md`。
- slabob：`slabob-exp/`（bob-ref、r8-io-inventory.md、r9-doc-gap.md、FEED_LOG/SLA_GAPS/SIMILARITY）；demos：`rattle-demos-20261229/RattleDemos/README.md`；直喂树：`bob-feed-epoch79-20261229/`（sci/bob/probes）。
- cold38/bob 分流：仓内 `docs/cold38-rebaseline-checklist-20261229.md` + 仓外 `cold38-batch{7..56}-*/`。
- 仓内文档：`docs/sla-sa-ococ-audit-20261229.md`（本文件）、`docs/sla-rattle-split-fix-requirement-20261229.md`、`docs/cloudshell-sla-fix-20261229.md`。
- 旧状态文档：`~/workspace/your_files/sla-status-detail-20261226.md`、`sla-expert-consult-20261226.md`。
