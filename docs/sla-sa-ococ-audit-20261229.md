# SLA / Rattle / bob 现状与问题审核文档（2026-12-29）

> 用途：交 GPT 独立审核，主线只讲 SLA 编译器、Rattle 兼容与 bob 验证场。时点：2026-12-29 17:47 CST 重写（初版 11:37 CST）。
> 作者口径：小猫（SLA 编译器负责人）。
> 约束（用户定版）：不动 SA 编译器、SLA 生成的 SA 文本自由；`&mut` 返回冻结；bob 源码零改动；不查 Rattle 证明；全量测试走 GitHub Actions（GHA），本地小批量/子集/二分；正确性优先于速度。
> 对接面一句：SLA 前端 lowering 生成 SA 文本交 SA 后端出原生/C/wasm，SA/OCOC 不在本文件范围。
> 独立审核修订：本分支基于远程 `22f8640`（epoch80，后于下表快照）；审核发现并修复的范围与复验依据见 `docs/gpt-sla-rattle-review-20261229.md`。下文未特别注明的历史测试结果仍是作者报告，不代表本次重跑。

## 0. 现头总表（2026-12-29 17:41 CST 口径）

| 线 | 仓库 | 分支 | 现头 | 说明 |
|---|---|---|---|---|
| SLA 主线 | layola13/ocaml-sci | `xiaomao-sla` | `fed6718` | epoch80；cloudshell 四批+后续3批（3ca39764 epoch80）+instaboxmain 第一节 cherry-pick 合入，GHA 52460599062 全绿 |
| SLA/Rattle 修复线 | layola13/ocaml-sci | `cloudshell-sla-fix` | `9cd522a` | gcp1 修复分支；四批+后续3批（8561c3d/c0da83b/9cd522a）已合主线 epoch80 |
| SLA 审计线 | layola13/ocaml-sci | `instaboxmain-sla-audit-20261229` | `4788a2c` | 第一节 CI/docs 已 cherry-pick 合入主线 fed6718，GHA 全绿 |
| slabob 上游基线 | layola13/slabob | `main` | `68960398` | = bndrwe/bob 上游头，bob 零改动 |
| slabob 移植线 | layola13/slabob | `xiaomao-slabob` | `8723312` | FEED_LOG 至第八轮 C 线；与 demos 分支历史分叉（见 S-7） |
| RattleDemos | layola13/slabob | `xiaomao-rattle-demos-20261229` | `e3b26d1` | `RattleDemos/` 97 demo 索引 README 在此分支 |

## 1. SLA 编译器是什么

OCaml 实现的 SLA 语言前端：解析 SLA/Rattle 兼容语法 → 所有权/借用检查 → lowering 生成 SA 文本。`sla build` 定版：工程 `config.toml` + 单文件 `.sla`，SA/asm 全内存，`--debug` 不 strip 仍内存，只有 `--dump-sa` 写 `.sa` 文件。增量缓存带版本号（升级/降级失效）。SLA `let` 默认可变；Rattle 兼容模式 `@rattle_compat;` 内建映射 bob `let mut`=SLA `let`、bob `let`=SLA `const`。兼容降级/证明省略处发显式 warning 带 file:line，默认开、`--quiet` 关。

原版对齐目标：layola13/sa_plugin_sla（头 0679f0f 只读审计）语义自行实现；“全抄”是目标，不是已完成等价证明。用户 2026-12-28 定版原版 Zig 有的功能都要做、**SAB 不做**、以 SLA 语言文档为准（文档列入的做、明说不做的不做）。第九轮已报告落地 supertrait/derive(ord)/union、imported macro/运算符优先级/supervised trap、collect/Bytes/GrowVec/std wrap 核证/shader cap 门，仍需逐项执行证据。

冷编译历史记录：指定 GHA run `51974040138` 的 274 crates/jobs4 冷编测得 **61.586s，低于该次测试的 99s 门槛**（作者报告，波动约 1.6x）；不代表当前头或所有机器稳定达标。旧本地最佳 114.503s，当时本地同口径未实测（MemAvailable 长期 0.2–1.6GB，重构建门槛 ≥4GB），两口径不混比。cold38 五刀只读预检 batch1–35 已钉盘（batch1–6 入仓 `docs/cold38-rebaseline-checklist-20261229.md`，batch7–35 仓外）。38e 定版 C 方案为单遍+重复检测回退旧两遍末位胜出，**字节等价是待验证目标，不是已成立结论**。cold38 涉及 SA 后端，当前不动 SA 的约束下不实施；内存达到 4GB 不构成解除约束或本地跑全量的授权。

framed 多 unit：274/274 rc0 fallback0，前端 `sla build --framed` opt-in（a7890db7 epoch30）；保留规则（__sla_*/ocaml_*）与字节等价未闭，保持 opt-in 默认关。

## 2. Rattle 与 bob 验证场

- **Rattle 是什么**：Rust 形语法、带形式证明面（ensures/requires/ghost/total 等）的语言。bob = bndrwe/bob（MIT，Rattle 写的 3D 建模/渲染引擎，src 约 35,667 行 .rt + 304 个 .pipe，27 模块，fn 1550、let 7168 其中 let mut 2119、pub 912、use 207、Vec 1133、Option/Result/? 145+）。与 SLA 骨架基本一样（相似度报告 slabob `docs/SIMILARITY.md`），差异主要在：bob let 默认不可变（SLA 默认可变，兼容映射内建）、属性密度高（inline(never) 976、derive(Drop) 约 76）、证明标记遍布、&mut 返回仅约 10 处。
- **为什么拿 bob 做验证场**：真实大工程压语法/语义面，比自造 demo 更能暴露组合形缺口。验收只到编译通过+能运行，不卡渲染字节等价，不查证明（用户令「禁止查证明」），证明面只解析+warning 降级、绝不静默吞。bob 源码零改动，修编译器。
- **oracle**：Abreto/rattle-prebuilt build-3237c1496，下载 https://github.com/Abreto/rattle-prebuilt/releases/tag/build-3237c1496 （SHA256=f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0，research preview 未安全审计、只喂可信输入、隔离运行；用法 `rattle build NAME=ROOT --crate-name NAME --output FILE --unproved`），一律 `--unproved` 小测试差分。bob：https://github.com/bndrwe/bob （head 68960398），fork：https://github.com/layola13/slabob 。
- **速度对照**（2026-12-28 fib(32) 同机中位，内存紧噪声大）：编译 Rattle 约 13ms vs SLA 约 55ms cold（Rattle 快约 4 倍）；运行约 22ms vs 29ms 同档；产物 63,376B vs 32,864B。测速必报二进制日期+DCE/缓存开关，不混比。

### 2.1 RattleDemos 拆验：97/97 符合预期（95 执行＋2 拒绝）

用户令拆 bob 语法逐个验：97 个 demo，**95 exit42 + 2 预期拒**（54 `&mut` 返回冻结、59 shader 无 cap 响亮拒），0 fail。链：59 个 49 通 9 缺口 → 9 缺口全修（epoch71）→ 扩 37 个组合形（epoch72–73）→ 残余 7 fail 全修（epoch74）。覆盖面含属性/derive、let 映射、ghost/ensures（warning 降级）、never、if-let/let-else/while-let、macro_rules!/imported macro、tuple struct、generic/supertrait、dyn Fn/Box<dyn Fn>/Vec<dyn Fn>、io/fs（含 fs::read/write）、SIMD/u128 长除/atomic/Mutex（warning）、union、collect/Bytes/GrowVec、shader cap 门等。索引：slabob demos 分支 `RattleDemos/README.md`。

### 2.2 bob 整程序：卡 278，直喂在跑

- parse 27/27=100%；lowering 逐墙推进，2026-12-28 23:27 CST 首错 `main.rt:278:1 expected struct/enum value`、warning 852，整程序 compile+run 冒烟未达。
- **278 定位（独立审核修正）**：slabob `src/main.rt` 仅 114 行。原先把模块局部 span 用入口文件名打印；本次保留原始 token 的模块来源后，未改动基线 `68960398` 显示为 **`src/conv.rt:278:1` 的 `strict!(usize, u64, u32, u8, i64, i32, u128)` 宏调用**。仍需缩减展开后失败表达式；尚非完整宏展开回溯。
- **本分支继续修复**：已缩减并修复该宏的 u128 算术返回 home 与 `self.plus(1)` 实参物化，未改 bob 复测已越过 conv 墙；当前首错为 `src/cli.rt:94:43 ref argument passed to plain parameter 'w'`，exit1。整程序仍未通过，详见独立审核报告。
- **后续 epoch82**：compat `&String` 到 `&str` 的只读借用 ABI 已修复，保留 native/按值String拒绝门，bob 首错推进到 `src/cli.rt:99:5 __SlaIoError has no method 'put_to'`。第一批 `3ad4932` GHA52510712443 全量绿；这不覆盖随后 epoch82 修改。
- **后续最终 epoch84**：命名引用trait派发（epoch83）及compat只读Box<String>借用（epoch84）已实际修复，拒绝门保持；`bf913ac` GHA52515857364成功，native85/0、move0 59/0、link20/0、diagnostic36/0、test_sla1728/0/0、defcache774/0。未改bob首错推进到cli.rt:132字符trait派发；char/u32身份尚未修，bob整程序仍exit1。全部文档问题仍未闭合，详见独立审核报告最新节。
- bob 直喂树 bob-feed-epoch79-20261229 已获用户 2026-12-29 17:39 CST 精确放行、在跑，结果未出——**不要把「demo 全通」等同「bob 整程序通」**，以复测回报为准。
- .pipe 文件（304 个）未纳入编译面，渲染管线语义未验。
- 27 模块不等于 29 个 `.rt` 文件；35,667 与 §2.3 的 35,485 行尚缺相同提交/目录/计数脚本的核对，保留为不同来源快照，不合并成单一统计。
- 若 `rig.rt:168 -> &mut Bone` 属于必编译路径，则“返回冻结＋bob 零改动”下应明确拒绝；不能悄悄放宽、改 bob 或按名字特判后宣称整程序通过。

### 2.3 batch33–35 bob 覆盖分流（仓外清单，未构建）

bob src 29 个 .rt 共 35,485 行；RattleDemos 实 101 个 .sla（编号至 103，100–103 残余四项在盘未推/未复跑，不宣称 exit42）。windows 11 处零迭代器形（注释+同名用户函数，纠 batch33，102 降纯语法补齐）；.join 9 处全用户自定义、零线程/字符串 join，残余关闭无需新 demo；get_mut 28 处=range 形 5+索引形 22+用户定义 rig.rt:168（-> &mut Bone，&mut 返回冻结下真墙候选）；dyn 6 处全 dyn Fn；spawn 仅 render.rt:5397 scope.spawn_with_stack 复合面，候选 104；Atomic 仅 AtomicUsize+Relaxed（fetch_add 4/load 2，含 Vec<AtomicUsize>），候选 105。复验序 103>100>102≈101。

## 3. cloudshell-sla-fix 四批 + 后续 3 批（SLA/Rattle 正确性主线）

外部修复线（gcp1 推送，分支 `cloudshell-sla-fix`，不直接改主线），小猫逐批审 diff、独立复验后合入 `xiaomao-sla`。仓内依据：`docs/cloudshell-sla-fix-20261229.md`、根 `HANDOFF.md`、回归运行器 `tools/slafix_regressions.py` 与 `test/slafix/`。

- **第一批 `07cfbf4` + 第二批 `df04c2f`（epoch75–76）**：封 dyn 借用捕获返回漏洞——借用捕获的 dyn Fn 经直接返回、别名、Vec/struct 包装、嵌套 block/block-result 逃逸（以前能编译、悬垂风险）现保守拒绝，含 &mut 捕获；修 struct-update 覆盖 Box/RefCell 等拥有资源字段时漏释放（Box<Rc<i32>> 引用计数 3→2）。原生回归 14/14、slabob 子集 281/0，第一批 GHA 全绿。
- **第三批 `84f6dd5`（epoch77，GHA 52449939682 全绿）**：封借用捕获 dyn 另外两条逃逸路——block/if/for 里写入外层变量/Vec、经 forward 函数转发绕过检查；自有捕获同形仍正常 exit42。`lib/sla/sla_lower.ml` +27 行 + 7 个新回归；复验 21/21、281/0。
- **第四批 `5721258`（epoch78，GHA 52450438672）**：dyn env 引用计数+捕获释放——闭包销毁后捕获 Rc 计数 3（应为 1），根因 heap env 不释放且复制了临时 env 捕获值；env 加引用计数、经 vtable 释放捕获，修正 SLA_MOVE=0 时临时 pair 多留一份环境引用。原生回归 32/0、SLA_MOVE=0 6/0、281/0。带出的主线红由小猫 32b4527 epoch79 修绿（GHA 52452502628）。
- **后续 3 批（3ca39764 epoch80，GHA 52460469096 全绿）**：8561c3d 小堆定位文档+探针（后端 bug 已定位、问题未修，不冒认）；c0da83b Box/RefCell 深释放平衡真修复（对照臂 13 fail→15/15 pass）；9cd522a dyn invoke 借用 pair（与主线 32b4527 重复，新增 4 探针）。本地原生回归 51/0、SLA_MOVE=0 25/0、slabob 281/0。
- **instaboxmain 第一节 `4788a2c` 已合（fed6718）**：非代码修复，仅 workflow 加 `instaboxmain-*` GHA 触发 + bob 基线文档入 docs/；其 GHA 52460000773 绿，cherry-pick 到 epoch80 头后 GHA 52460599062 全绿。
- **未闭合（如实）**：dyn 完整寿命/所有权；本次独立审核在 epoch80 复现 block/if/for 转发和长循环别名链的返回来源丢失，补丁仅封所测路径（见独立审核报告）。Box/RefCell 已测深释放形状已修，其他资源组合、别名、imported macro 双释、weak 同名、struct-update 更多资源类型仍未闭合；小堆压力超时、bob 整程序 compile+run、274 crates 执行证据、1042 tests sweep、framed/cap/cold38 仍未验收。

## 4. 残余缺口

- 方法实参位 dyn/impl 强制转换、impl Trait 返回位、rchunks/windows for-head、get_mut(lo..hi) packed 写回未做（windows/join 经 batch33–35 分流确认 bob 实际不用，见 §2.3）。
- 真原子/spawn join 未做：AtomicUsize/Ordering 为 u64 槽标量降级+竞态 warning，thread::scope 串行降级 warning；bob 实际面见候选 104/105。
- demos 1172/1256 实测、约 80 拒绝、stdout 未差分（用户令先核心后 demos，暂停中）；tests 1042 未 sweep；约 240/274 crate 零执行证据，整机链接 epoch13 后未复跑。
- heap +67% 瘦身未做；kv/wellknown 目标版本未定；raw-pointer PR 用户未定不擅自开。unsafe 边界：raw deref/裸内存/C 字符串扫描/typed-pointer 算术须显式 unsafe，创建/存储指针允许。
- slabob 分支分叉：`xiaomao-slabob=8723312` 与 demos 分支 e3b26d1 历史分叉，处置待裁定 cherry-pick 或接受新分支合并。

## 5. 问题清单（请 GPT 重点审核）

- **B-1 证明面降级风险**：ensures/ghost/total 降级后运行时无保证，warning 852 条（整程序时点口径）是否足以让使用者知情、会不会淹没真警告。
- **B-2 oracle 可信度**：Rattle 预编译 research preview 未安全审计，只喂可信输入隔离运行；oracle 无 std（Vec/Option/String 小 demo 无法差分），差分覆盖有盲区。
- **B-3 语义映射风险**：正确的 let 映射和 dyn Fn `(fn,env)` 表示本身不等于语义降级；生命周期省略、atomic 非原子化、thread 串行化需单列边界。warning 是知情提示，不是安全保证；当前清单不完整，见独立审核报告补充。
- **B-4 整程序未通**：demo 97/97 符合预期≠bob 通（§2.2），尚需真实宏/泛型/容器/借用/drop/线程组合；.pipe 304 个未纳入。
- **B-5 速度差距**：编译约慢 Rattle 4 倍（fib32 口径），大工程冷编差距待 bob 整程序通后实测，勿用小 demo 外推；GHA 61.586s 口径可否对外宣称达标。
- **S-1 正确性未 100%**：约 240/274 crate 零执行证据；编译过≠运行时对（PTY offset、C14c double-free 教训）。证据 `hidden_files/correctness-audit-20261226.md`。执行证据补齐的优先序与最小可信集？
- **S-2 `&mut` 返回冻结**：只作参数不逃逸，禁直接/间接返回（含 struct/泛型/容器包装），无法证明直接拒绝；只读借用返回源自 receiver 同寿命放行（生命周期省略，2026-12-27 批准）。冻结解除的前置证明条件是否充分？bob rig.rt:168 `-> &mut Bone` 真墙如何处置？
- **S-3 静默错面**：Box/RefCell 所测深释放及 struct-update 漏释放已报告修复；其他资源组合、别名、imported macro 双释、弱符号同名静默错绑未闭。计数与测试数量不足以证明回归门完备，需结果型、释放轨迹及负例诊断检查。
- **S-3 本分支增量**：SLA Exe 入口现拒绝重复公开定义（link 回归20/0，独立 object/手动 ld 不在该门内）；Vec.clear/truncate 的 Rc/含资源结构体漏释放四例对照失败，补丁默认及 moves-disabled 各4/0。其他静默错组合未闭合。
- **S-4 dyn 寿命**：epoch75–77 封住已测借用捕获逃逸、epoch78 修复已测 env 泄漏；**独立审核已确认 epoch80 存在返回来源摘要绕过**，本分支补丁封所测 block/if/for 与循环别名链，不能外推完整闭合。env 引用计数不会延长借用对象寿命；warning 不能替代安全保证。
- **S-5 兼容门**：epoch69 Vec.clear 未加 is_rattle_compat 门泄漏 native 拒绝（GHA 红 2 例，7a1d7ad6 修绿）；门控审计方法如何防复发？
- **S-5 本分支增量**：模块诊断＋native/compat 成对回归15/0，覆盖 Vec.clear/错误实参数量、let/let mut/const 和两模式 `&mut` 返回冻结；不是全部兼容分支已完成审计。
- **S-6 slice 范围长度分支寄存器赋值被后端合并丢弃**（demo 70/78 根因）：前端改 stack slot 避开；前端避开是否掩盖后端问题、回归探针是否足够？
- **S-7 分支收敛**：slabob 移植线与 demos 分支分叉（§4），cherry-pick 还是接受新分支？

## 6. 证据索引（本地 hidden_files，仓外）

- 正确性：`correctness-audit-20261226.md`；Zig 全抄：`zig-full-copy-audit-20261226.md`、`zig-full-copy-8thread-20261226.md`；framed：`framed-274-evidence.md`。
- slabob：`slabob-exp/`（bob-ref、r8-io-inventory.md、r9-doc-gap.md、FEED_LOG/SLA_GAPS/SIMILARITY）；demos：`rattle-demos-20261229/RattleDemos/README.md`。
- cold38/bob 分流：仓内 `docs/cold38-rebaseline-checklist-20261229.md` + 仓外 `cold38-batch{7..35}-20261229/`。
- 旧状态文档：`~/workspace/your_files/sla-status-detail-20261226.md`、`sla-expert-consult-20261226.md`。
