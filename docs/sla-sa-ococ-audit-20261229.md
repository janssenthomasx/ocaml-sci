# SLA / Rattle / bob 现状与问题审核文档（2026-12-30 最新版）

> 用途：交专家独立审核并帮忙修复，主线只讲 SLA 编译器、Rattle 兼容与 bob 验证场。时点：2026-12-30 下午更新（bob 合入 epoch86 + GHA 修复四轮后，主线现头 7106e92，GHA 仍红 3 例见 §0/§2.2/S-11；底稿 2026-12-29 21:40 CST，初版 2026-12-29 11:37 CST）。
> 作者口径：小猫（SLA 编译器负责人）。远程头于 2026-12-30 上午经 fine-token connector 现核（见 §0）。
> 约束（用户定版）：不动 SA 编译器、SLA 生成的 SA 文本自由；`&mut` 返回 native 冻结，2026-12-30 09:12 CST 裁定仅 `@rattle_compat` 兼容层、&mut 返回源自 `&mut self` receiver 时 warning 降级放行；bob 源码零改动；不查 Rattle 证明；全量测试走 GitHub Actions（GHA），本地小批量/子集/二分；正确性优先于速度；原版 Zig SLA 有的功能都要做、**SAB 不做**、以 SLA 语言文档为准。
> 对接面一句：SLA 前端 lowering 生成 SA 文本交 SA 后端出原生/C/wasm，SA/OCOC 不在本文件范围。

## 0. 现头总表（2026-12-30 上午现核）

| 线 | 仓库 | 分支 | 现头 | 说明 |
|---|---|---|---|---|
| SLA 主线 | layola13/ocaml-sci | `xiaomao-sla` | `7106e92` | **epoch86**，bob-feed 合入 fcd41b0（父 d0d9c08 epoch85 docs）+ GHA 修复四轮 8c71d7f→fa2ca15→42731c4→7106e92；**GHA 52670389390 仍红**（test_sla full 3 败：r9l get_mut trait put、gapfix-c Box dyn Fn forward capture、face4 chan String payload MemoryLeak，见 S-11）；含小堆修复 a235d89 epoch81、GPT 分支合入（§3.1/3.2）、bob 整程序 compile+run 冒烟（§2.2） |
| bear 后端线 | layola13/ocaml-sci | `bear-ocaml-asm` | `4247e58` | 2026-12-30 下午现核已越过 6f7c052（ruili emit_c + WASM 基线时点 BEAR 报 test_wasm 302/0、test_sla 1259/0、test_sci 937/0，CI 唯一红 tls flake）；下次同步以现头 4247e58 为 pin 并核小堆 b20ac7f 是否已合入去重 |
| GPT 修复线 | layola13/ocaml-sci | `gpt-sla-rattle-audit-fix-20261229` | `abd2a11` | 5 笔 epoch84，4 批修复+34 回归，已合主线 24cff91 epoch85 |
| 小堆修复线 | layola13/ocaml-sci | `bear-heap-probe-20261229` | `b20ac7f` | BEAR 临时分支；我方已 cherry-pick 合主线 a235d89 epoch81；**未合入 bear 主线**，下次同步 bear 现头时注意去重 |
| SLA/Rattle 修复线 | layola13/ocaml-sci | `cloudshell-sla-fix` | `9cd522a` | gcp1 修复分支；四批+后续3批（8561c3d/c0da83b/9cd522a）已合主线 epoch80 |
| SLA 审计线 | layola13/ocaml-sci | `instaboxmain-sla-audit-20261229` | `4788a2c` | 第一节 CI/docs 已 cherry-pick 合入主线 fed6718，GHA 全绿 |
| slabob 上游基线 | layola13/slabob | `main` | `68960398` | = bndrwe/bob 上游头，bob 零改动 |
| slabob 移植线 | layola13/slabob | `xiaomao-slabob` | `8723312` | FEED_LOG 至第八轮 C 线；与 demos 分支历史分叉（见 S-9） |
| RattleDemos | layola13/slabob | `xiaomao-rattle-demos-20261229` | `e3b26d1` | `RattleDemos/` 97 demo 索引 README 在此分支 |

## 0.1 仓库与编译器获取地址（专家复现入口）

- **SLA 编译器源码**：https://github.com/layola13/ocaml-sci ，分支 `xiaomao-sla`（现头 7106e92 epoch86）。**无公开二进制 release**，须源码构建：OCaml 4.14.1 / dune 3.14.0（apt 口径），仓内 `dune build bin/main.exe`（内存紧时 `-j 1`）。`sla build` 定版：工程 `config.toml` + 单文件 `.sla`，SA/asm 全内存，`--debug` 不 strip 仍内存，只有 `--dump-sa` 写 `.sa` 文件；bob 直喂形如 `main.exe build --fn-size-error 100000 bob/src/main.rt -o <out>`（fn-size 阈值放宽口径见 §2.2）。增量缓存带版本号（升级/降级失效）。
- **原版 Zig SLA（语义对照）**：https://github.com/layola13/sa_plugin_sla ，只读审计头 `0679f0f`；语义全抄、自己实现，SAB 除外。
- **bob 验证场**：上游 https://github.com/bndrwe/bob （MIT，head `68960398`）；fork https://github.com/layola13/slabob （`main`=68960398 上游基线、`xiaomao-slabob`=8723312 移植线、`xiaomao-rattle-demos-20261229`=e3b26d1 demos 线）。
- **Rattle 预编译 oracle**：https://github.com/Abreto/rattle-prebuilt/releases/tag/build-3237c1496 ，SHA256=`f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0`。⚠️ research preview 未安全审计，只喂可信输入、隔离运行。用法一律带证明关闭：`rattle build NAME=ROOT --crate-name NAME --output FILE --unproved`，小测试差分；用户令「禁止查证明」，不拉上游 rattle 源码树 stdlib。oracle 无 std，Vec/Option/String 小 demo 无法差分（盲区见 B-2）。

## 1. SLA 编译器是什么

OCaml 实现的 SLA 语言前端：解析 SLA/Rattle 兼容语法 → 所有权/借用检查 → lowering 生成 SA 文本。SLA `let` 默认可变（示例勿写 `let mut`）；Rattle 兼容模式 `@rattle_compat;` 内建映射 bob `let mut`=SLA `let`、bob `let`=SLA `const`。兼容降级/证明省略处发显式 warning 带 file:line，默认开、`--quiet` 关。`&mut` 只在 SLA 前端、不进 SA；只作参数不逃逸，禁直接/间接返回（含 struct/泛型/容器包装），无法证明直接拒绝不静默降级；只读借用返回源自 receiver 同寿命放行（生命周期省略，2026-12-27 批准）；&mut 返回 native 冻结至下一版本，兼容层 self 来源降级为 2026-12-30 新裁定且已落地合入 epoch86（§2.2、S-2）。

原版对齐：layola13/sa_plugin_sla 语义全抄、自己实现；第九轮已落 supertrait/derive(ord)/union、imported macro/运算符优先级/supervised trap、collect/Bytes/GrowVec/std wrap 核证/shader cap 门。

冷编译：GHA 口径 274 冷编 **61.586s ≤99s 达标**（jobs4，run 51974040138，方差约 1.6x）；旧本地最佳 114.503s，本地同口径未实测——MemAvailable 长期约 0.4–2.0GB（2026-12-30 晨约 0.47GB、合入时约 1.9–2.1GB，间歇曾过 4GB 又回落），重构建门 4GB 多数时点未达，两口径不混比。cold38 五刀只读预检 batch1–62 已钉盘（batch1–6 入仓 `docs/cold38-rebaseline-checklist-20261229.md`，batch7 起仓外 `hidden_files/cold38-batch{7..62}-*/`），38e 定版 C 方案（单遍+重复检测回退旧两遍末位胜出，无条件字节等价），**未构建**、等内存 ≥4GB 照 RUNBOOK R0→baseline→38a→38e 推进。

framed 多 unit：274/274 rc0 fallback0，前端 `sla build --framed` opt-in（a7890db7 epoch30）；保留规则（__sla_*/ocaml_*）与字节等价未闭，保持 opt-in 默认关；invoke cap/SIMD 车道序等按 epoch85 取形、epoch86 未变，BEAR 核对仍欠。

## 2. Rattle 与 bob 验证场

- **Rattle 是什么**：Rust 形语法、带形式证明面（ensures/requires/ghost/total 等）的语言。bob = bndrwe/bob（MIT，Rattle 写的 3D 建模/渲染引擎，src 约 35,667 行 .rt + 304 个 .pipe，27 模块，fn 1550、let 7168 其中 let mut 2119、pub 912、use 207、Vec 1133、Option/Result/? 145+）。与 SLA 骨架基本一样（相似度报告 slabob `docs/SIMILARITY.md`），差异主要在：bob let 默认不可变（SLA 默认可变，兼容映射内建）、属性密度高（inline(never) 976、derive(Drop) 约 76）、证明标记遍布、&mut 返回仅约 10 处。
- **为什么拿 bob 做验证场**：真实大工程压语法/语义面，比自造 demo 更能暴露组合形缺口。验收只到编译通过+能运行，不卡渲染字节等价，不查证明，证明面只解析+warning 降级、绝不静默吞。bob 源码零改动，修编译器。
- **速度对照**（2026-12-28 fib(32) 同机中位，内存紧噪声大）：编译 Rattle 约 13ms vs SLA 约 55ms cold（Rattle 快约 4 倍）；运行约 22ms vs 29ms 同档；产物 63,376B vs 32,864B。测速必报二进制日期+DCE/缓存开关，不混比。

### 2.1 RattleDemos 拆验：95/97

用户令拆 bob 语法逐个验：97 个 demo，**95 exit42 + 2 预期拒**（54 `&mut` 返回冻结、59 shader 无 cap 响亮拒），0 fail。链：59 个 49 通 9 缺口 → 9 缺口全修（epoch71）→ 扩 37 个组合形（epoch72–73）→ 残余 7 fail 全修（epoch74）。覆盖面含属性/derive、let 映射、ghost/ensures（warning 降级）、never、if-let/let-else/while-let、macro_rules!/imported macro、tuple struct、generic/supertrait、dyn Fn/Box<dyn Fn>/Vec<dyn Fn>、io/fs（含 fs::read/write）、SIMD/u128 长除/atomic/Mutex（warning）、union、collect/Bytes/GrowVec、shader cap 门等。索引：slabob demos 分支 `RattleDemos/README.md`。RattleDemos 实 101 个 .sla（编号至 103，100–103 残余四项在盘未推/未复跑，不宣称 exit42，复验序 103>100>102≈101）。

### 2.2 bob 整程序：compile+run 冒烟已通，已合入 epoch86

- **结果（2026-12-30）**：bob 整程序 **compile 通过、run 冒烟通**，已合入主线 **`fcd41b0` epoch86**（父 d0d9c08 epoch85），其后 GHA 修复四轮至现头 **`7106e92`**；GHA 首跑 52665102964 红（diagnostic 1 + test_sla computed-string 10 败），四轮修复（computed-string buf 所有权、Rc<String> &str 门、compat let adopt+scope 释放、remove/pop borrow binder、adopted tombstone）后 **GHA 52670389390 仍红 3 例**（S-11），bob 冒烟每轮复跑保持通（warning2452，--help/spec/version/spec cli exit0）。口径如实：compile 用 `--fn-size-error 100000` 放宽既有构建选项（默认阈值 5000 仍卡 cli__tell 6564 / export__glb 20859 / export__material 11751，前端 put!/cat! 内联展开过大，**fn-size outlining 未做**）；warning **2452**，fallback=1（fsin 汇编 fallback），产物 11,403,912B（合入树复跑口径）；run `--help`/无参 exit0 636B usage、`spec` exit0 3368B、`version` exit0 40B（`bob 1.3.2` + URL，尾多一空行）、`spec cli` exit0 3745B。bob 源码零改动、SA 编译器不动、不查证明；**不证明渲染输出正确**，.pipe 304 个未纳入编译面。
- **路径**：parse 27/27；首错 `main.rt:278`（拼接位置）→ `render.rt:3741` → `rig.rt:168`（warning 2362）→ 用户 2026-12-30 09:12 CST 裁定兼容降级 → 逐墙 19 堵（rig450 Arc<Vec> len、text50/502/625、unwrap287 元组布局、uv268、render501 &mut 切片重借、math456 take void、SA ptr_add/load &SLA_STR、UseAfterMove/PhiStateConflict/IDX_MISS/MemoryLeak 等）→ compile exit0 → run OOM/segfault 链修复 → 冒烟通。
- **&mut 兼容降级已落地**：`mut_return_sourced_from_self`（每个返回值含嵌套块须源自 self，闭包内不扫）+ compat/&mut self/Mut_ref 来源证明门 + warning 带 file:line（rig.rt:168:5 一条，文案明示 native 仍冻结、exclusivity 未证明）；trait 普通方法门放行、dyn 声明门保持冻结；泛型方法门 compat+Self_mut+来源证明、泛型自由函数拒绝。探针五面：compat self 放行+warning exit42、explicit return 放行 exit42、native 同形冻结拒绝、compat 参数来源拒绝、compat 方法参数来源拒绝（合入树复跑全对）。
- **run 根因择要（均 lib/sla）**：32GiB OOM 三层——Vec<i32> slice repack 双重 stride、span 切片双重 pair load、packed slice copy 每字节泄漏（登记+调用后释放）；computed string 栈累积 segfault（heap alloc+语句后释放）；block String 结果槽静态 maxlen 过期溢出；Piece &str dispatch 误选 &String 自递归；&mut 写回被嵌套调用 drain 吃掉（pending_writeback_floors，inflate 距离 extra bits 丢失）；unsafe 块 String 赋值未 loop-carried；char literal dispatch 误选 u32（'\n' 打印 decimal 10）。探针含 inflate 与 python zlib 同字节、bits_exact_extra、mut_writeback_argcall 等。
- **合入与合并期修复**：直喂树（基 c41e562 epoch79，脏 8 文件 +7381/-403）经用户 2026-12-30 10:34 CST 精确放行 rebase 到 d0d9c08，冲突 5 处（lower 2/mono 3）保主线 u128/named-reference/borrow-receiver 修复；epoch 79→86。合并期子集回归抓出并修 4 处 feed 回归：Vec.push 臂 guard 绑整个 alternatives 致 native push 全拒、u128 typed 实参诊断、显式 `&mut Box<String>` 对 &str 误放行、`&Box<dyn Fn>` iter binder invoke 少 load slot 段错误。合入验证：slafix 回归 **85/85**、RattleDemos **95 exit42 + 2 预期拒**、mutret 五面、bob 冒烟复跑（上）。
- **残余风险（如实）**：fn-size outlining 未做；packed slice copy 在 callee 返回借用 slice 参数时释放悬垂（ret_borrow_origin 未接入 lower_arg/dyn 调用点）；Vec→slice 打包与 String concat O(n²)（string_push_grow 15s 超时）；char 变量（非 literal）dispatch 与 u32 不可区分；version 尾多空行；Mutex 串行无真锁、generic empty 不真清空、Vec::new prim 期望默认 u64、float op_add Real 单字段假设、array map 非 prim 所有权、split_at_mut 解构后半 len、String clear len 读回等既有风险未扩大。

### 2.3 batch33–62 bob 覆盖分流（仓外清单，只读分诊、未构建验证）

候选登记到 **132**（batch57–62 新增 Sep/Quoted 读尾、Real/V3 续、Rng 双引擎、Motion、Stack BVH 等，清单 `hidden_files/cold38-batch{57..62}-20261230/`）。择要：mem take/swap/replace 高频、unsafe/async/HashMap/原始指针/net 全 0、derive(Drop) 76 处、macro_rules 16 处；iter 229/collect 仅 2、any/all/find 短路 99；as 转换 713（as usize 517）、wrapping_ 153、format!/println! 全 0（自建 w! 661+cat! 65）；match 264/if-let 179、enum 7 个全硬形（借用载荷 enum 候选）；trait 18 无 supertrait、impl 140、dyn 6 全 &dyn Fn；Vec 独大、HashMap/BTreeMap 0、as_bytes 视图真墙；from_utf8 失败形三类；as_str().span() 子切片链 13 处；words!113/cat!67/put!257 三宏同骨架靠 Piece by-value trait 18 实现逐段 put_to（put! 最大须同批）；free! 334 处 empty+forget 两步不可降级（同族 discard/let_go/renew/replace_by、into_bytes 3 处并入）；w! 661 处 ≤16B ASCII 打 u128、t! 48 处 >16B 两级 const+S.1 依赖数组长+first<const N>+Tight(&B) static 提升四件缺一不可、m! 251 处 const 子串查 packed::MESSAGES 首匹配查无编译期拒；cat!/words! 零参/尾逗号 bob 0 用例但宏定义允许必须收；matches! 34 处（或模式 17、守卫 3），不移动 scrutinee、const 名模式不得当绑定恒真；Fixed 25 处/Jf 18 处，非有限三政策不可统一（Jf 写 0、Jn 写 null、Fixed 写 inf/NaN）；byte() 42 处实为同名四函数、items() 26 处三函数，所有权谱互斥不可按名合并；V3 三 Real 字段无算子 impl（命名方法，算子形须拒）、mul 只收 Real 标量、len 溢出 inf 不换 hypot、axis(a>=2) 给 z 不 panic、min/max NaN 不对称禁指令 lowering、norm 阈值 l>1e-300 否则回退 z 轴。windows 11 处零迭代器形、.join 9 处全用户自定义（残余关闭）、get_mut 28 处=range 5+索引 22+rig.rt:168、spawn 仅 render.rt:5397 scope.spawn_with_stack、Atomic 仅 AtomicUsize+Relaxed。清单在 `hidden_files/cold38-batch{36..62}-20261230/`（batch33–35 在 20261229 目录）。

## 3. cloudshell-sla-fix 四批 + 后续 3 批（SLA/Rattle 正确性主线）

外部修复线（gcp1 推送，分支 `cloudshell-sla-fix` 现头 9cd522a，不直接改主线），小猫逐批审 diff、独立复验后合入 `xiaomao-sla`。仓内依据：`docs/cloudshell-sla-fix-20261229.md`、根 `HANDOFF.md`、回归运行器 `tools/slafix_regressions.py` 与 `test/slafix/`。

- **第一批 `07cfbf4` + 第二批 `df04c2f`（epoch75–76）**：封 dyn 借用捕获返回漏洞——借用捕获的 dyn Fn 经直接返回、别名、Vec/struct 包装、嵌套 block/block-result 逃逸（以前能编译、悬垂风险）现保守拒绝，含 &mut 捕获；修 struct-update 覆盖 Box/RefCell 等拥有资源字段时漏释放（Box<Rc<i32>> 引用计数 3→2）。原生回归 14/14、slabob 子集 281/0，第一批 GHA 全绿。
- **第三批 `84f6dd5`（epoch77，GHA 52449939682 全绿）**：封借用捕获 dyn 另外两条逃逸路——block/if/for 里写入外层变量/Vec、经 forward 函数转发绕过检查；自有捕获同形仍正常 exit42。`lib/sla/sla_lower.ml` +27 行 + 7 个新回归；复验 21/21、281/0。
- **第四批 `5721258`（epoch78，GHA 52450438672）**：dyn env 引用计数+捕获释放——闭包销毁后捕获 Rc 计数 3（应为 1），根因 heap env 不释放且复制了临时 env 捕获值；env 加引用计数、经 vtable 释放捕获，修正 SLA_MOVE=0 时临时 pair 多留一份环境引用。原生回归 32/0、SLA_MOVE=0 6/0、281/0。带出的主线红由小猫 32b4527 epoch79 修绿（GHA 52452502628）。
- **后续 3 批（3ca39764 epoch80，GHA 52460469096 全绿）**：8561c3d 小堆定位文档+探针（后已修复合入，见 §3.1）；c0da83b Box/RefCell 深释放平衡真修复（对照臂 13 fail→15/15 pass）；9cd522a dyn invoke 借用 pair（与主线 32b4527 重复，新增 4 探针）。本地原生回归 51/0、SLA_MOVE=0 25/0、slabob 281/0。
- **instaboxmain 第一节 `4788a2c` 已合（fed6718）**：非代码修复，仅 workflow 加 `instaboxmain-*` GHA 触发 + bob 基线文档入 docs/；GHA 全绿。
- **未闭合（如实）**：dyn 完整寿命/所有权（provenance 标记可能在调用摘要/参数传播中丢失）、深释放、别名、imported macro 双释、weak 同名、struct-update 更多资源类型、274 crates 执行证据、1042 tests sweep、framed/cap/cold38。

### 3.1 小堆修复链（写死，2026-12-29 晚闭合）

**提交到哪里：主线 `xiaomao-sla` 的 `a235d89`（epoch81），GHA 52516596265 全绿。** 链条：cloudshell 后续批 `8561c3d` 定位+探针（direct 读 sa_heap_mt+1 误判、堆锁死循环、gnu-as OOM exit235，当时未修）→ BEAR 专线确认属其后端面并修复，临时分支 `bear-heap-probe-20261229=b20ac7f`（基 bear 893034d）→ 小猫独立复跑探针（htch-runtime，SA_HEAP_MB=4，64+128+dyn100 ×20万：基线 epoch80 gnu/direct 双 OOM 235，修复后双 ok rc0）→ cherry-pick 合入主线 **`a235d89` epoch81**。两 bug：① alloc 内联把 64/128 块类别编号写错（1/2，应 2/4），与 free 不一致、永不回收，churn OOM；② obj_encode PC32 addend 偏一字节，读到 sa_heap_mt+1 误判多线程、锁可能不放。归属：cloudshell 定位、BEAR 修复、小猫复验合入，不冒认。**注：b20ac7f 当时未合入 bear 主线（6f7c052 时点），bear 现头已 4247e58，下次同步先核是否已合入再去重。**

### 3.2 GPT 分支合入与需求文档（2026-12-29 晚）

- **GPT 分支 `gpt-sla-rattle-audit-fix-20261229` 现头 `abd2a11`**（5 笔、epoch84，基 22f8640）：4 批修复+34 回归，原生回归 85/85、全量 test_sla 1728/1728、缓存测试 774/774；修 dyn 借用逃逸、重复公开定义、模块诊断、Vec 释放、u128、引用 trait 派发、String/Box 字符串借用；char/u32 仍 8/9 未完（差字符转换作方法接收者路径，如实）。小猫审后合入主线 **`24cff91` epoch85，GHA 52521588759 全绿**，合入时保留主线 epoch81 小堆修复，epoch 升 85 防缓存串。
- **拆分快速修复验证需求文档 `f52e545`**（docs-only）：`docs/sla-rattle-split-fix-requirement-20261229.md`，目标拆小 demo 快速修复验证 SLA Rattle 语法，残余按优先级、流程拆 demo→Rattle oracle `--unproved` 差分→修编译器→exit42→子集+GHA→回 bob 整程序。
- **Rattle 工程 toml 兼容待做**：bob 工程靠 toml 定模块/入口，`sla build` 定版已有工程 `config.toml`+单文件 `.sla`；Rattle 工程 toml 格式须兼容读入并映射到 SLA 工程模型，否则整程序直喂只能手工拼模块。未做，登记待办。

## 4. 残余缺口

- 方法实参位 dyn/impl 强制转换、impl Trait 返回位、rchunks/windows for-head、get_mut(lo..hi) packed 写回未做（windows/join 经分流确认 bob 实际不用，见 §2.3）。
- 真原子/spawn join 未做：AtomicUsize/Ordering 为 u64 槽标量降级+竞态 warning，thread::scope 串行降级 warning；bob 实际面见候选 104/105。
- 候选 104–132 已登记待建 demo（§2.3），优先序请专家审（S-10）；demo 100–103 未复跑。
- fn-size outlining 未做（默认阈值卡三函数，§2.2）；packed copy 借用返回悬垂、String concat O(n²)、char 变量 dispatch、version 尾空行（§2.2 残余风险）。
- demos 1172/1256 实测、约 80 拒绝、stdout 未差分（用户令先核心后 demos，暂停中）；tests 1042 未 sweep；约 240/274 crate 零执行证据，整机链接 epoch13 后未复跑。
- heap +67% 瘦身未做；kv/wellknown 目标版本未定；raw-pointer PR 用户未定不擅自开。unsafe 边界：raw deref/裸内存/C 字符串扫描/typed-pointer 算术须显式 unsafe，创建/存储指针允许。
- Rattle 工程 toml 兼容未做（§3.2）；char/u32 8/9 未完（§3.2）。
- slabob 分支分叉：`xiaomao-slabob=8723312` 与 demos 分支 e3b26d1 历史分叉，处置待裁定 cherry-pick 或接受新分支合并。
- cold38 开建未动、本地 274 冷跑未实测（内存门，§1）；framed 保留规则/字节等价未闭，invoke cap/SIMD 取形 BEAR 核对仍欠。

## 5. 问题清单（请专家重点审核/帮忙修复）

- **B-1 证明面降级风险**：ensures/ghost/total 降级后运行时无保证，warning 2362 条（整程序 rig.rt:168 时点口径）是否足以让使用者知情、会不会淹没真警告。
- **B-2 oracle 可信度**：Rattle 预编译 research preview 未安全审计，只喂可信输入隔离运行；oracle 无 std（Vec/Option/String 小 demo 无法差分），差分覆盖有盲区。
- **B-3 语义映射风险**：let mut/let 映射、生命周期省略、dyn Fn (fn,env) pair、atomic 标量降级、thread 串行降级、Mutex 串行降级均为兼容降级，与 Rattle 原语义不等价处靠 warning 明示，清单是否完整。
- **B-4 整程序冒烟通≠渲染正确**：compile+run 冒烟已通（§2.2，fn-size 放宽口径），但输出未差分、.pipe 304 个未纳入；下一步验证集（spec/导出/渲染金样）如何最小可信？
- **B-5 速度差距**：编译约慢 Rattle 4 倍（fib32 口径），bob 整程序 compile 约 56s（合入树复跑、内存紧口径）与 Rattle 整程序对照未测，勿用小 demo 外推；GHA 61.586s 口径可否对外宣称达标。
- **S-1 正确性未 100%**：约 240/274 crate 零执行证据；编译过≠运行时对（PTY offset、C14c double-free 教训）。证据 `hidden_files/correctness-audit-20261226.md`。执行证据补齐的优先序与最小可信集？
- **S-2 `&mut` 返回：兼容降级已落地合入 epoch86，请审残余边界**：native 冻结不变；仅 `@rattle_compat`、&mut 返回源自 `&mut self` receiver 时 warning 降级（探针五面 §2.2）。非 self 来源、容器/struct/泛型包装、别名逃逸、forward 转发、dyn 声明门是否仍全拒？provenance 判定（tail+全部 return、闭包内不扫）有无绕过形？冻结解除（native）的最终前置证明条件是否充分？
- **S-3 静默错面**：深释放、别名、imported macro 双释、弱符号同名静默错绑未闭（struct-update 漏释放已修，Rc 3→2）；四批+后续3批后最小复现与回归门是否完备？
- **S-4 dyn 寿命**：借用捕获逃逸已封（epoch75–77）、env 泄漏已修（epoch78，Rc 3→1），但完整寿命/所有权未闭合，provenance 丢失面是否仍有绕过路径？warning 不能替代安全保证。
- **S-5 兼容门**：epoch69 Vec.clear 未加 is_rattle_compat 门泄漏 native 拒绝（GHA 红 2 例）；epoch86 合并期又抓出 Vec.push guard 绑 alternatives 致 native push 全拒、显式 &mut Box<String> 误放行（均已修，slafix 85/85）。门控审计方法如何系统化防复发（native 负例矩阵）？
- **S-6 slice 范围长度分支寄存器赋值被后端合并丢弃**（demo 70/78 根因）：前端改 stack slot 避开；前端避开是否掩盖后端问题、回归探针是否足够？
- **S-7 framed/cap**：framed 保留规则（__sla_*/ocaml_*）与字节等价未闭、invoke wrapper cap token 传递/间接调用计费、SIMD 车道序/对齐/extract-insert 现头原文，BEAR 核对仍欠；opt-in 默认关是否足够隔离风险？
- **S-8 直喂合入已完成，请审合并正确性**：rebase 到 d0d9c08、冲突 5 处保主线修复、epoch86、子集回归抓修 4 处（§2.2）。冲突解法（aggregate_home ?expected、u128+expected、bt_shapes 双臂、receiver 恢复+autoref、长度前缀+named_shape）有无语义丢失？+7433/-435 大 diff 的审查切分建议？
- **S-9 分支收敛**：slabob 移植线与 demos 分支分叉（§4），cherry-pick 还是接受新分支？bear 同步 pin 现头 4247e58 且小堆 b20ac7f 去重，顺序如何？
- **S-11 epoch86 GHA 仍红 3 例（请专家优先帮忙）**：① `slabob r9l get_mut trait put` exit233（本地 native 复现 run=1，while-let `Some(l)=out.get_mut(j)` 后 `l.put(..)` 写回丢失，SA 显示 push home 多一层 load）；② `gapfix-c Box dyn Fn forward capture` exit233（本地 native exit42，test_sla 解释器口径 trap，feed 新增 main 返回处 dyn_release 与闭包捕获 copy 释放疑双释）；③ `face4 chan struct tuple string chan payloads` MemoryLeak（`let s: String = format(..); sc.send(s)` computed buf 寄存器泄漏，adopted 追踪双模式会与 binding release 双释）。三例均 bob-feed 合入回归，bob 整程序冒烟不受影响。
- **S-10 候选 104–132 优先序**：§2.3 分流均为只读未构建，哪些是 bob 整程序真墙、哪些可降级 warning、哪些必须响亮拒绝？Rattle 工程 toml、char/u32 1/9、cold38 五刀与本地冷编实测的排序？

## 6. 证据索引（本地 hidden_files，仓外）

- 正确性：`correctness-audit-20261226.md`；Zig 全抄：`zig-full-copy-audit-20261226.md`、`zig-full-copy-8thread-20261226.md`；framed：`framed-274-evidence.md`。
- slabob：`slabob-exp/`（bob-ref、r8-io-inventory.md、r9-doc-gap.md、FEED_LOG/SLA_GAPS/SIMILARITY）；demos：`rattle-demos-20261229/RattleDemos/README.md`；直喂树：`bob-feed-epoch79-20261229/`（sci/bob/probes）。
- cold38/bob 分流：仓内 `docs/cold38-rebaseline-checklist-20261229.md` + 仓外 `cold38-batch{7..62}-*/`；直喂日志 `bob-feed-epoch79-20261229/FEED_LOG_20261230.md`。
- 仓内文档：`docs/sla-sa-ococ-audit-20261229.md`（本文件）、`docs/sla-rattle-split-fix-requirement-20261229.md`、`docs/cloudshell-sla-fix-20261229.md`。
- 旧状态文档：`~/workspace/your_files/sla-status-detail-20261226.md`、`sla-expert-consult-20261226.md`。
