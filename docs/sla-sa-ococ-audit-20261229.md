# SLA / SA / OCOC 现状与问题审核文档（2026-12-29）

> 用途：交 GPT 独立审核。时点：2026-12-29 17:41 CST 更新（初版 11:37 CST）（`git ls-remote`，只读）。
> 作者口径：小猫（SLA 编译器负责人）；SA/OCOC 他人线只写与小猫的对接面并注明来源时点，不冒认他人进度。
> 约束（用户定版）：不动 SA 编译器、SLA 生成的 SA 文本自由；`&mut` 返回冻结；bob 源码零改动；不查 Rattle 证明；全量测试走 GitHub Actions（GHA），本地小批量/子集/二分；正确性优先于速度。

## 0. 分支现头总表（2026-12-29 17:41 CST）

| 线 | 仓库 | 分支 | 现头 | 说明 |
|---|---|---|---|---|
| SLA 主线 | layola13/ocaml-sci | `xiaomao-sla` | `fed6718` | epoch80；cloudshell 四批+后续3批（3ca39764 epoch80）+instaboxmain 第一节 cherry-pick 合入，GHA 52460599062 全绿（见 §1.2c/1.2d） |
| SLA/Rattle 修复线 | layola13/ocaml-sci | `cloudshell-sla-fix` | `9cd522a`起 | gcp1 修复分支；四批+后续3批（8561c3d/c0da83b/9cd522a）已合主线 epoch80 |
| SLA 审计线 | layola13/ocaml-sci | `instaboxmain-sla-audit-20261229` | `4788a2c` | 第一节 CI/docs 已 cherry-pick 合入主线 fed6718，GHA 全绿 |
| SA 上游（bear） | layola13/ocaml-sci | `bear-ocaml-asm` | `893034d` | 2026-12-28 已合并入 xiaomao-sla（epoch69，39e6911）；此后 bear 未再前进（现核仍 893034d） |
| ocaml-sci 主干 | layola13/ocaml-sci | `main` | `db5fb79` | 非小猫工作线，仅备查 |
| slabob 上游基线 | layola13/slabob | `main` | `68960398` | = bndrwe/bob 上游头，bob 零改动 |
| slabob 移植线 | layola13/slabob | `xiaomao-slabob` | `8723312` | FEED_LOG 至第八轮 C 线；与 demos 分支历史分叉（见问题 S-9） |
| RattleDemos | layola13/slabob | `xiaomao-rattle-demos-20261229` | `e3b26d1` | `RattleDemos/` 97 demo 索引 README 在此分支 |
| SA 后端仓 | layola13/ocaml-sa | `main` | `cb08d6c` | v0.1.87 线（komodo 提交信息口径）；小猫只读不对此仓提交 |
| SA wasm 线 | layola13/ocaml-sa | `feat/wasm-mem-v2-20261228` | `d619b9d` | 小火车 wasm 线（对接面，来源 2026-12-29 截图/远程现核） |
| SA C 样例 | layola13/ocaml-sa | `sample/ruili-c-hello` | `dc215d6` | ruili C 线样例（对接面） |
| OCOC 主线 | layola13/ococ | `cat-sla-overwrite` | `740a0c5` | 已较 2026-12-26 记录的 c27192f4 前进（Sunny TUI102 同头）；OCOC 暂停中（见 §3） |
| OCOC serve 线 | layola13/ococ | `cat-sla-serve-merge-20261223` | `8c7abfd` | serve 接线未合入主线 |
| OCOC 上游 | layola13/ococ | `main` | `69add95` | OCaml 原版线 |

注：ocaml-sa 另有一同名分支 `xiaomao-rattle-demos-20261229=cb08d6c`（等于其 main、无 demos 内容），系误建/空分支，不用管，建议删除以免混淆（待审 Q0）。

---

## 1. SLA 编译器（小猫主线）

### 1.1 是什么
OCaml 实现的 SLA 语言前端：解析 SLA/Rattle 兼容语法 → 所有权/借用检查 → lowering 生成 SA 文本 → SA 后端出原生/C/wasm。`sla build` 定版：工程 `config.toml` + 单文件 `.sla`，SA/asm 全内存，`--debug` 不 strip 仍内存，只有 `--dump-sa` 写 `.sa` 文件。增量缓存带版本号（升级/降级失效）。SLA `let` 默认可变；Rattle 兼容模式 `@rattle_compat;` 内建映射 bob `let mut`=SLA `let`、bob `let`=SLA `const`。兼容降级/证明省略处发显式 warning 带 file:line，默认开、`--quiet` 关。

### 1.2 slabob 验证场与 RattleDemos（2026-12-29 上午）
- bob = bndrwe/bob（MIT，Rattle 写的 3D 引擎，src 约 35,667 行 .rt + 304 个 .pipe，27 模块）。验收口径：编译通过 + 能运行，不卡渲染字节等价；Rattle oracle = Abreto/rattle-prebuilt build-3237c1496，预编译下载地址：https://github.com/Abreto/rattle-prebuilt/releases/tag/build-3237c1496 （rattle 二进制 SHA256=f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0，research preview 未安全审计、只喂可信输入、隔离运行；用法 `rattle build NAME=ROOT --crate-name NAME --output FILE --unproved`），一律 `--unproved` 小测试差分，禁止查证明。bob 源码：https://github.com/bndrwe/bob （MIT，head 68960398），fork：https://github.com/layola13/slabob 。
- 整程序现状（时点口径）：parse 27/27=100%；lowering 逐墙推进，2026-12-28 23:27 CST 首错 `main.rt:278:1 expected struct/enum value`、warning 852，整程序 compile+run 冒烟未达。定位补充：slabob `src/main.rt` 仅 114 行，278 为模块拼接/宏展开后位置、非源文件行号，最小回归须先映射回实际函数/表达式；instabox 基线复测仍 main.rt:278 拒绝、853 warning。bob 直喂树 bob-feed-epoch79-20261229 已获用户 2026-12-29 17:39 CST 精确放行、在跑，结果未出——**请审核时以复测回报为准，不要把「demo 全通」等同「bob 整程序通」**。
- RattleDemos（用户令拆语法逐个验）：97 个 demo，**95 exit42 + 2 预期拒**（54 `&mut` 返回冻结、59 shader 无 cap 响亮拒），0 fail。链：59 个 49 通 9 缺口 → 9 缺口全修（epoch71）→ 扩 37 个组合形（epoch72–73）→ 残余 7 fail 全修（epoch74）。覆盖面含属性/derive、let 映射、ghost/ensures（warning 降级）、never、if-let/let-else/while-let、macro_rules!/imported macro、tuple struct、generic/supertrait、dyn Fn/Box<dyn Fn>/Vec<dyn Fn>、io/fs（含 fs::read/write）、SIMD/u128 长除/atomic/Mutex（warning）、union、collect/Bytes/GrowVec、shader cap 门等。索引：slabob demos 分支 `RattleDemos/README.md`。
- 速度对照（2026-12-28 fib(32) 同机中位，内存紧噪声大）：编译 Rattle 约 13ms vs SLA 约 55ms cold（Rattle 快约 4 倍）；运行约 22ms vs 29ms 同档；产物 63,376B vs 32,864B。测速必报二进制日期+DCE/缓存开关，不混比。

### 1.2b bob / Rattle 说明与问题（给审核者）
- **Rattle 是什么**：Rust 形语法、带形式证明面（ensures/requires/ghost/total 等）的语言；bob 是其真实工程样本（3D 建模/渲染引擎，35,667 行 .rt、304 个 .pipe、27 模块，fn 1550、let 7168 其中 let mut 2119、pub 912、use 207、Vec 1133、Option/Result/? 145+）。与 SLA 骨架基本一样（用户判断，相似度报告 slabob `docs/SIMILARITY.md`），差异主要在：bob let 默认不可变（SLA 默认可变，兼容映射内建）、属性密度高（inline(never) 976、derive(Drop) 约 76）、证明标记遍布、&mut 返回仅约 10 处。
- **为什么拿 bob 做验证场**：真实大工程压语法/语义面，比自造 demo 更能暴露组合形缺口；验收只到编译+运行，不查证明（用户令「禁止查证明」），证明面只解析+warning 降级、绝不静默吞。
- **bob/Rattle 侧问题清单**：
  - B-1 证明面降级风险：ensures/ghost/total 降级后运行时无保证，warning 852 条（整程序时点口径）是否足以让使用者知情、会不会淹没真警告，待审。
  - B-2 oracle 可信度：Rattle 预编译为 research preview 未安全审计，只喂可信输入隔离运行；oracle 无 std（Vec/Option/String 小 demo 无法差分），差分覆盖有盲区。
  - B-3 语义映射风险：let mut/let 映射、生命周期省略、dyn Fn (fn,env) pair、atomic 标量降级、thread 串行降级均为兼容降级，与 Rattle 原语义不等价处靠 warning 明示，待审清单是否完整。
  - B-4 整程序未通：demo 全通≠bob 通，首错链与 warning 数见 1.2；.pipe 文件（304 个）未纳入编译面，渲染管线语义未验。
  - B-5 速度差距：编译约慢 Rattle 4 倍（fib32 口径），大工程冷编差距待 bob 整程序通后实测，勿用小 demo 外推。

### 1.2c cloudshell-sla-fix 四批修复（2026-12-29 中午，SLA/Rattle 正确性主线）
外部修复线（gcp1 推送，分支 `cloudshell-sla-fix`，不直接改主线）按已验证批次提交，小猫逐批审 diff、独立复验后合入 `xiaomao-sla`。仓内依据：`docs/cloudshell-sla-fix-20261229.md`、根 `HANDOFF.md`、回归运行器 `tools/slafix_regressions.py` 与 `test/slafix/`。
- **第一批 `07cfbf4` + 第二批 `df04c2f`（epoch 75–76，已合主线 df04c2f）**：封 dyn 借用捕获返回漏洞——借用捕获的 dyn Fn 经直接返回、别名、Vec/struct 包装、嵌套 block/block-result 逃逸（以前能编译、悬垂风险）现保守拒绝，含 &mut 捕获；修 struct-update 覆盖 Box/RefCell 等拥有资源字段时漏释放（Box<Rc<i32>> 基线引用计数 3，修复后预期 2）。14 个原生回归 14/14、slabob 子集 281/0；第一批 GHA 全绿，小猫独立复验一致后合入。
- **第三批 `84f6dd5`（epoch 77，已合主线，GHA run 52449939682 全绿）**：封借用捕获 dyn 另外两条逃逸路——在 block/if/for 里写入外层变量/Vec、经 forward 函数转发绕过检查；自有捕获同形仍正常 exit42。改动 `lib/sla/sla_lower.ml` +27 行 + 7 个新回归；小猫复验原生回归 21/21、slabob 子集 281/0。
- **第四批 `5721258`（epoch 78，已合主线现头，GHA run 52450438672）**：dyn env 引用计数 + 捕获释放——闭包销毁后捕获 Rc 计数错误为 3（应为 1），根因 heap env 不释放且复制了临时 env 捕获值；env 加引用计数、经 vtable 释放捕获内容，同步复制与借用调用路径，并修正 SLA_MOVE=0 时临时 pair 多留一份环境引用。原生回归 32/0、SLA_MOVE=0 子集 6/0、slabob 子集 281/0。
- **未闭合（如实，不宣称全部修复）**：dyn 完整寿命/所有权系统（provenance 标记可能在调用摘要/参数传播中丢失）、深释放、别名、imported macro 双释、weak 同名、struct-update 更多资源类型、小堆压力探针超时未验收、bob 整程序 compile+run、274 crates 执行证据、1042 tests sweep、framed/cap/cold38。SA、bob 源码、暂停中的 OCOC 均未改动。

### 1.2d 今日后续（2026-12-29 下午）
- **cloudshell 后续 3 批已合（3ca39764 epoch80）**：8561c3d 小堆定位文档+探针（SA 后端 bug：direct 读 sa_heap_mt+1 误判、堆锁死循环、gnu-as OOM exit235，问题未修归 SA 负责方，不冒认）；c0da83b Box/RefCell 深释放平衡真修复（对照臂 13 fail→合并树 15/15 pass）；9cd522a dyn invoke 借用 pair（与主线 32b4527 重复，新增 4 探针）。本地原生回归 51/0、SLA_MOVE=0 25/0、slabob 281/0，GHA 52460469096 全绿。第四批带出的主线红已由小猫 32b4527 epoch79 修绿（GHA 52452502628）。
- **instaboxmain 第一节 4788a2c 已合（fed6718）**：非代码修复，仅 workflow 加 `instaboxmain-*` GHA 触发 + bob 基线文档入 docs/；其 GHA 52460000773 绿，cherry-pick 到 epoch80 头后 GHA 52460599062 全绿。
- **batch33–35 bob 覆盖分流（仓外清单，未构建）**：bob src 29 个 .rt 共 35,485 行；RattleDemos 实 101 个 .sla（编号至 103，100–103 残余四项在盘未推/未复跑，不宣称 exit42）。windows 11 处零迭代器形（注释+同名用户函数，纠 batch33，102 降纯语法补齐）；.join 9 处全用户自定义、零线程/字符串 join，残余关闭无需新 demo；get_mut 28 处=range 形 5+索引形 22+用户定义 rig.rt:168（-> &mut Bone，&mut 返回冻结下真墙候选）；dyn 6 处全 dyn Fn；spawn 仅 render.rt:5397 scope.spawn_with_stack 复合面，候选 104；Atomic 仅 AtomicUsize+Relaxed（fetch_add 4/load 2，含 Vec<AtomicUsize>），候选 105。复验序 103>100>102≈101。
- **值守**：中继值守由每分钟改每 15 分钟（2026-12-29 17:39 CST 用户定，定时额度所致），muse 消息处理延迟上限随之 15 分钟。

### 1.3 冷编译与 cold38
- 口径：`tools/coldbuild_ococc.sh --cold --object --emit-obj --jobs4` + SA_TIMING 四段，语料 framed-clean 274 crates。
- 结论：**GHA 口径 274 冷编 61.586s ≤99s 达标**（jobs4，run 51974040138，方差约 1.6x）；旧本地最佳 114.503s；**本地同口径未实测**（本机 MemAvailable 长期 0.2–1.6GB，2026-12-29 11:37 CST 约 0.79GB，重构建门槛 ≥4GB）。GHA 与本地口径不混比。
- cold38（五刀优化 38a–38e）只读预检 batch1–30 已钉盘：batch1–6 入仓 `docs/cold38-rebaseline-checklist-20261229.md`，batch7–35 仓外 `hidden_files/cold38-batch{7..35}-20261229/`（33–35 为 bob 分流，见 §1.2d）（执行序/回滚面/证据包/异常恢复/go-no-go/38e C 规格/开建手册/值班表/校验规格/回退决策树等）。38e 定版 C 方案（单遍+重复检测回退旧两遍末位胜出，无条件字节等价）。38c getenv 58 直读名、SA_MEM2REG/SA_INDEX_FUSION default-on 已钉。**未构建**，等内存 ≥4GB 照 batch20 一页纸 R0→baseline→38a→38e，每刀子集二分 + .o md5 硬门。

### 1.4 framed 多 unit
BEAR framed SAUNIT1/SAOBJ1，274/274 rc0 fallback0；前端 `sla build --framed` opt-in（a7890db7 epoch30）。verbatim/weak 已过，**保留规则（__sla_*/ocaml_*）与字节等价未闭**，保持 opt-in 默认关。证据 `hidden_files/framed-274-evidence.md`。

### 1.5 Zig 原版对齐
原版 layola13/sa_plugin_sla（头 0679f0f 只读审计）语义全抄（自己实现），用户 2026-12-28 定版：原版 Zig 有的功能都要做，**SAB 不做**，以 SLA 语言文档为准（文档列入的做、明说不做的不做）。第九轮已落 supertrait/derive(ord)/union、imported macro/运算符优先级/supervised trap、collect/Bytes/GrowVec/std wrap 核证/shader cap 门。文档盘点 `slabob-exp/r9-doc-gap.md`：SLA_FRONTEND 文档滞后实现约 4 天，真缺口分 A 借用/drop、B async 等组。

### 1.6 SLA 问题清单（现象 / 影响 / 证据 / 处置 / 待审）
- **S-1 正确性未 100%**：约 240/274 crate 零执行证据，整机链接 epoch13 后未复跑；编译过≠运行时对（PTY offset、C14c double-free 教训）。证据 `hidden_files/correctness-audit-20261226.md`。处置：P0 补执行差分。待审：执行证据补齐的优先序与最小可信集。
- **S-2 demos 暂停**：1172/1256 实测、约 80 拒绝、stdout 未差分（用户令先核心后 demos）。待审：恢复 demos 时的差分口径。
- **S-3 tests 1042 未 sweep**；弱符号同名静默错绑风险未闭。待审：sweep 策略与弱符号规则。
- **S-4 `&mut` 返回冻结**：只作参数不逃逸，禁直接/间接返回（含 struct/泛型/容器包装），无法证明直接拒绝；只读借用返回源自 receiver 同寿命放行（生命周期省略，2026-12-27 批准）。速度稳定后下个版本再议。待审：冻结解除的前置证明条件是否充分。
- **S-5 drop 深释放静默错族、struct update 别名差分、imported macro 双释**：struct-update 覆盖拥有资源字段漏释放已修（§1.2c 第一/二批，Rc 3→2）；深释放、别名、宏双释、struct-update 更多资源类型仍未闭合。待审：最小复现集与回归门设计。
- **S-6 dyn 残余**：Vec<dyn Fn>/Box<dyn Fn>/heap env 逃逸已通（epoch72）；借用捕获逃逸返回/外层写入/forward 转发已封（epoch75–77），dyn env 泄漏已修（epoch78，Rc 3→1，§1.2c）；但 dyn 完整寿命/所有权未闭合（provenance 可能在调用摘要/参数传播中丢失，warning 不能替代安全保证），小堆压力探针超时未验收。残余方法实参位 dyn/impl 强制转换、impl Trait 返回位、rchunks/windows for-head、get_mut(lo..hi) packed 写回未做。dyn 寿命系统请重点审。
- **S-7 真原子/spawn**：AtomicUsize/Ordering 为 u64 槽标量降级+竞态 warning（crew 并行有竞态明示）；thread::scope 串行降级 warning；spawn join 未做。待审：降级 warning 是否足以防误用。
- **S-8 兼容放宽误伤 native**：epoch69 Vec.clear 未加 is_rattle_compat 门泄漏 native 拒绝（GHA 红 2 例，7a1d7ad6 修绿）。教训：兼容面必须门内。待审：门控审计方法。
- **S-9 slabob 分支分叉**：`xiaomao-slabob=8723312` 与 demos 分支 e3b26d1 历史分叉，demos 推不进移植线；fine-token 对 slabob 只读，SSH deploy key 推。处置待裁定 cherry-pick 或接受新分支合并。待审：分支收敛方案。
- **S-10 slice 范围长度分支寄存器赋值被 native 后端合并丢弃**（demo 70/78 根因）：前端改 stack slot 避开，未动 SA；疑 SA mem2reg 同形 bug，已建议 BEAR 侧修（见 A-1）。待审：前端避开是否掩盖后端 bug、回归探针是否足够。
- **S-11 heap +67% 瘦身未做**；kv/wellknown 目标版本未定；raw-pointer PR 用户未定不擅自开。unsafe 边界：raw deref/裸内存/C 字符串扫描/typed-pointer 算术须显式 unsafe，创建/存储指针允许。

## 2. SA 后端（对接面，只读核实）
分工（2026-12-26 OCOC 暂停后）：BEAR=asm、ruili=C、小火车=wasm、Sunny=JS，全力 SA 底层；小猫=SLA 前端，与 BEAR 专线对齐（frontend/defcache/cap）。小猫不动 SA 编译器。
已知对接事实：
- bear 2a82854（SA 级 C/wasm 后端、DCE 默认）2026-12-27 合入（fc9cedb epoch32），测速同档略慢约 4–6%，C/wasm 冒烟 exit42，sdiv wrap 探针旧 SIGFPE→新 exit42。
- bear 893034d（mem2reg+coalesce 0592f56 + ruili emit_c seg101 + --emit-obj）2026-12-28 合入 epoch69，重叠 bin/main.ml+lib/emit_asm.ml 人工核过，SA_MEM2REG/SA_INDEX_FUSION 双登记。
- BEAR 口径：dyn Fn 走 (fn,env) pair + extern/cap 边界；SIMD 车道与 u128 先标量降级落 SA；u128 div/rem 前端长除 2026-12-29 BEAR 确认可接受（除零 panic、溢出 wrap 与 SA 一致、探针覆盖边界；体积/帧爆再改 extern helper）；shader 走 extern+cap token、无 cap 响亮拒（demo 59 已验）；framed 仍 opt-in。
- ocaml-sa main=cb08d6c（v0.1.87 线）；wasm 线 feat/wasm-mem-v2-20261228=d619b9d（2026-12-29 上午仍有推送，来源截图）；ruili C 样例 sample/ruili-c-hello=dc215d6。以上仅远程头核实，内部进度未核、不冒认。

SA 问题清单（对接面）：
- **A-1 mem2reg 同形 bug 疑点**：slice 范围长度分支寄存器赋值合并丢弃（S-10），前端已避开。待审：后端是否同根、最小 SA 复现。
- **A-2 framed 保留规则/字节等价未闭**：verbatim/weak 过，保留规则与 .o 字节等价未过，framed 不默认开。待审：等价判据（字节 vs 语义）与闭合路径。
- **A-3 cap 计费/边界细节**：shader/dyn extern cap token 已落地前端门，后端计费与 cap 语义细节待 BEAR 补答（epoch/defcache/SIMD 车道/cap 计费）。待审：cap 是否可绕过。
- **A-4 冷编 emit_asm 最大头**：四段中 emit_asm 合计最大，cold38 五刀针对面在此。待审：五刀顺序与 md5 硬门是否足够防回归。
- **A-5 弱符号/同名**：与 S-3 同面，后端 weak verbatim 已过但保留规则未闭。

## 3. OCOC（暂停线）
- 状态：2026-12-26 晚用户暂停 OCOC（成果保留），BEAR/ruili/小火车/Sunny 转 SA 底层，小猫继续 SLA。完整版/完整 TUI 未达，无可用完整版本；不推进直到用户重开。
- 分支：`cat-sla-overwrite=740a0c5`（现核，已含 Sunny TUI 至 102 同头；2026-12-26 记录 c27192f4 为 TUI78 合并点）；serve 接线 `cat-sla-serve-merge-20261223=8c7abfd` 未合入，真实回复/多轮/tool-loop 未证明。
- 口径（若恢复）：完整行为等价为底线；serve 服务器模式不跑 run；opencode 格式严格 1:1（含 sqrequest/system prompt/tool 组装），一点不同即 429，429 配额本身不算问题；完整版才交付、不测临时包；`--run-file` 全员禁用；Hark H18（19.87MB 线）暂停合并、条件参考（clone/compile/run 先行，任一失败不合）。
- 问题清单：
  - **O-1 完整 TUI 未达**：TUI 分支堆叠至 100+ 线，主线合并与完整界面未闭。待审：恢复时合并策略与验收面。
  - **O-2 serve 未合/未证明**：8c7abfd 接线未合，真回复未验。待审：1:1 字节差分门设计。
  - **O-3 H18 条件参考**：基于旧版优化、无 TUI 完整版基线，不直接合并。待审：吸收条件。

## 4. 请 GPT 重点审核的问题
- Q0：ocaml-sa 同名空分支删除与分支命名防混淆。
- Q1：demo 95/97 全通对 bob 整程序 compile+run 的推论边界——组合形还缺什么类？
- Q2：S-1/S-5 静默错面（深释放、别名、宏双释、弱符号；struct-update 漏释放已修）在四批修复后的最小复现与回归门是否完备？
- Q3：`&mut` 冻结 + 生命周期省略的安全论证缺口；四批修复后 dyn 借用捕获逃逸封锁与 env 引用计数是否闭合，还是 provenance 丢失面仍有绕过路径？
- Q4：cold38 五刀顺序、38e C 方案字节等价论证、md5 硬门充分性；GHA 61.586s 口径可否对外宣称达标？
- Q5：framed 保留规则/字节等价未闭时 opt-in 的风险面；A-1 mem2reg 疑点归属。
- Q6：兼容门（is_rattle_compat）审计方法，防 S-8 类泄漏复发。
- Q7：OCOC 恢复时的合并/验收策略（O-1/O-2/O-3）。

## 5. 证据索引（本地 hidden_files，仓外）
- 正确性：`correctness-audit-20261226.md`；Zig 全抄：`zig-full-copy-audit-20261226.md`、`zig-full-copy-8thread-20261226.md`；framed：`framed-274-evidence.md`。
- slabob：`slabob-exp/`（bob-ref、r8-io-inventory.md、r9-doc-gap.md、FEED_LOG/SLA_GAPS/SIMILARITY）；demos：`rattle-demos-20261229/RattleDemos/README.md`。
- cold38：仓内 `docs/cold38-rebaseline-checklist-20261229.md` + 仓外 `cold38-batch{7..35}-20261229/`。
- 旧状态文档：`~/workspace/your_files/sla-status-detail-20261226.md`（提交 17c1e214）、`sla-expert-consult-20261226.md`。
