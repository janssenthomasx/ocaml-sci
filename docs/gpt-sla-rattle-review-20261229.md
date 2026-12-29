# SLA / Rattle 独立审核与修复（2026-12-29）

## 结论与边界

本轮不是仅修改问题文档：实际修复了 dyn 返回来源丢失、重复公开定义错绑、模块诊断错位、Vec 删除元素漏释放，以及 bob `conv.rt` 的 u128 lowering 缺口。**文档全部问题尚未闭合，bob 整程序尚未通过。**

- 仓库 `layola13/ocaml-sci`，独立分支 `gpt-sla-rattle-audit-fix-20261229`。
- 实际基线 `22f8640e85c3405d9729b8e44c94f4fadea51fe3`（epoch80），不是历史快照 `fed6718`；缓存 epoch 升为 81，旧缓存不得绕过新安全检查。
- bob 只读基线 `layola13/slabob/main=689603988d84789473f795b675bbe93106859ee0`，源码零改动；不查 `proofs/`。
- 不修改 SA 编译器；修改仅涉及 SLA 前端、SLA build 入口、测试与文档。不放宽 `&mut` 返回冻结；全量仅 GHA，本地仅子集。
- 独立核实历史 GHA [52460599062](https://github.com/layola13/ocaml-sci/actions/runs/52460599062)：head=`fed6718821b31b58cf9ac08f1fae0e9b3c4c4a7a`，full/native/moves-disabled/defcache 成功。**不能把历史绿灯算成本分支验收。** 本分支 push 触发 `sla-full-test`，具体 run/结果以 GitHub 为准。

## 已修复与对照证据

### 1. S-4：dyn 返回来源摘要

`lib/sla/sla_lower.ml:ensure_ret_view` 以前扫描内层 block/for 后丢掉外层写入，while 只扫两次；词法 shadow 会覆盖旧来源，跨函数 64 轮限额后可能把未收敛摘要当作无借用。

修复：作用域退出恢复 shadow、传播外层写入、if 分支合并、循环参数来源求不动点；跨函数摘要触及限额未收敛时保守包含全部参数，不以资源限额代替安全证明。

- 11 个 `test/slafix/dyn_summary_*.sla`：epoch80 **6 passed / 5 failed**，其中 5 条负例被错误放行。
- 本分支默认及 `SLA_MOVE=0`：各 **11 passed / 0 failed**；负例必须拒绝且含 `borrowed capture`，拥有捕获正例真实 native exit42，stdout/stderr 为空。
- 覆盖 block/if/for、shadow、while 多轮链和拥有捕获对照；不是完整 dyn provenance / 寿命证明，match、副作用组合等仍需审计。

### 2. S-3：重复公开定义不再按链接顺序错绑

三个 SLA unit，a/b 都有 `extern fn same` 定义，入口只有声明。基线链接成功，仅交换 a/b 顺序即 native exit10 → exit32，属于静默错绑。

新增 `lib/sla/sla_link.ml` 从 SLA 生成文本提取有函数体的 `@export` 定义；`bin/main.ml` 的 SLA Exe 串行、fork pool、framed 入口在调用 ld 前拒绝重复定义，诊断含符号名和两个来源路径。普通同名 helper 仍合法，外部无体声明不算重复，不修改 SA weak 实现。

fork 元数据使用权限受限的临时文件，避免父进程 wait、子进程大报告写满 pipe 的死锁；元数据缺失/不完整响亮失败，正常回收删除，无 SA/asm 文本落盘。

`python3 tools/slafix_link_regressions.py`：**20 passed / 0 failed**：

- extern / `@no_mangle`、两种对象顺序、jobs1/2、debug；普通同名 helper 两例 native exit42。
- 两例大导出报告验证不死锁、尾部重复不遗漏。
- framed 使用 `tools/slafix_framed_fixture.py` 的**协议夹具**，返回故意无效的 object；只验证前端在 ld 前拒绝，绝不声称真实 BEAR 后端或产物等价通过。
- `build --object` 的独立产物和用户自行调用 ld 不在这道 Exe 链接门内。

### 3. B-1/B-4：模块诊断来源

原始 Rattle token 的物理 span 身份绑定模块文件；`Sla_error.format/warn` 读取来源，编译入口 reset 清空映射。避免模块局部行号误挂到 crate 入口。

- 最小两模块负例明确为 `part.rt:1:30: undefined variable 'absent'`，不再指向 main。
- bob 原先 `main.rt:278` 实际为 `conv.rt:278` 的 `strict!(usize, u64, u32, u8, i64, i32, u128)`。
- 仅覆盖保留原始 span 的路径，不是完整 macro expansion backtrace；合成/复制 span 仍有 fallback。

### 4. S-3/S-5：Vec.clear/truncate 的资源释放和兼容门

两种操作此前只释放 Box/RefCell，Rc 及含 Rc 的结构体被删去后仍残留引用。修复为使用 Vec drop 相同的 `has_releasable_interior/release_at` 遍历，先释放被删元素再缩短长度，保留容量；只读引用不释放 pointee。

- `vec_clear_rc/vec_clear_nested/vec_truncate_rc/vec_truncate_nested`：epoch80 native exit **3/2/4/3**（应 42），**0 passed / 4 failed**。
- 本分支默认及 `SLA_MOVE=0`：各 **4 passed / 0 failed**，检查 strong_count、保留元素、truncate 超出原长度、clear 后复用及容器最终释放。
- native `Vec.clear` 保持拒绝。`tools/slafix_diagnostic_regressions.py` 加入相同 body、只切换 directive 的成对测试：clear/参数个数、let/let mut/const、`&mut` 返回冻结，连同模块错误与两模式冒烟共 **15 passed / 0 failed**。这是一道防复发门，不是所有 compat 分支已审计。

### 5. B-4：bob conv 首墙的 u128 缺口

缩减实际 `strict!` 宏发现：u128/i128 虽用注入 struct 表示，算术/一元/转换结果却未被 aggregate_home 接收；`self.plus(1)` 的无后缀整数字面量也未按 u128 参数处理。

修复仅复用已有 u128 运算 lowering，按参数类型物化无后缀字面量；显式 i32 参数不冒充 u128。

- `bob_strict_u128` 保留 seven-type 重复宏与全部 Strict/Shift 方法，执行高位运算、up、乘除余数/移位；`u128_expression_home` 覆盖 tail/return、i128 负号、cast、表达式实参；`u128_typed_argument` 为拒绝对照。
- epoch80 **1 passed / 2 failed**；本分支默认及 `SLA_MOVE=0` 各 **3 passed / 0 failed**。
- 未修改 bob 再编译：已越过 conv 墙，当前首错 **`src/cli.rt:94:43: ref argument passed to plain parameter 'w' in sla unit 21`**，exit1。不删模块、不改 bob、不跳过此检查；仍无整程序可执行验收。

## 本地最终复验与 GHA

| 范围 | 结果 |
|---|---|
| `dune build -j2 bin/main.exe test/test_sla.exe test/sla_def_cache_test.exe` | exit0；仅构建，不是全量执行 |
| 新增 18 例 slafix，默认 / `SLA_MOVE=0` | 各 18/0 |
| 多 unit ABI | 20/0 |
| 模块来源与成对兼容门 | 15/0 |
| 既有 dyn 原生子集 | 27/0 |
| 既有 deep/drop/call 原生子集 | 24/0 |
| `test_sla --only-views` | 59/0/0 |
| `test_sla --only-slabob` | 281/0/0 |
| `test_sla --only-face3` | 5/0/0 |
| `git diff --check`，bob `git status --short` | 通过；bob 干净 |

本地不运行完整 test_sla / defcache / demos sweep。GHA native runner 现有 69 例，新 18 例加入 moves-disabled；link 与 diagnostic 独立步骤，full/defcache 原有验收保留，不跳过失败测试。

## 其余问题：明确未闭合 / 阻塞

- **B-1/B-3**：warning 不能保障证明省略、原子非原子化、线程串行化后的安全；未核完所有降级。当前原子/线程是功能边界，不冒认真并发等价。
- **B-2**：本轮未下载执行 research-preview oracle，差分盲区仍在；只能可信输入隔离测试，不能以该工具作安全认证。
- **B-4/S-2**：bob cli 参数墙尚未修；`rig.rt:168 -> &mut Bone` 且多处调用已确认。在 `&mut` 返回冻结＋bob 零改动约束下，这是真冲突，不能绕过；.pipe 渲染未验。
- **B-5**：fib 和 GHA 61.586s 均历史测量，不能外推本头性能。cold38 属 SA 后端，本轮禁改，内存充足也不授权实施。
- **S-1**：仓外 hidden_files 未完整获取；274 crate 的执行覆盖、1042 sweep、demos stdout 差分仍缺。编译成功/demo 通过不替代这些。
- **S-3/S-4**：已测漏释放与错绑路径修复，不等于所有 alias / imported macro 双释 / struct-update 资源组合 / dyn 寿命闭合。
- **S-6**：保留 SLA stack-slot workaround；SA slice 寄存器合并以及小堆 direct 编码/runtime reuse 缺陷均未修（禁改 SA）。不能换大堆冒认通过。
- **framed**：真实后端、保留规则、字节/执行等价未验，仍 opt-in。
- **S-7**：slabob 分叉收敛是需用户裁定的仓库操作，未合并/改主线/强推。

下一批先小规模缩减 cli 墙与 imported macro 资源组合；必须保持冻结和零改动边界。另请 SA 负责方处理后端反例，再由 SLA 原生执行复验。

## 后续批：cli 显式字符串借用（epoch82）

- 第一批 `3ad4932e2ad3da758e09df5d3ab132e368a8a796` 已提交推送，[GHA 52510712443](https://github.com/layola13/ocaml-sci/actions/runs/52510712443) **completed/success**：native 69/0、moves-disabled 43/0、link20/0、diagnostic15/0、**test_sla full 1728/0/0、defcache 774/0**。这些只证明第一批，不覆盖随后修改。
- cli.rt:94 缩减为 `which(&copy("hello"), "hello")`。`&str` 规范化为只借用的 `(ptr,len)` 参数，不是 pref slot，原入口误按 plain 参数拒绝显式 `&String`。
- `lower_arg` 只在 Rattle compat 且参数标记 `pstr` 时解开只读 Ref，复用字符串借用 ABI；不解开 Ref_mut，不影响 native、不放宽按值 String 和非字符串参数，更不改变 `&mut` 返回冻结。
- 两个新回归 epoch80 **1/1**，epoch82 默认及 `SLA_MOVE=0` 均 **2/0**；正例覆盖临时返回 String、重复借用后仍可读；负例按值 String 仍拒绝。新增两组成对门后 diagnostic 为 **19/0**；views **59/0/0**、slabob **281/0/0**。缓存升 epoch82 防旧失败/放行缓存干扰。
- 未修改 bob 继续复测越过 cli.rt:94，目前首错 **`cli.rt:99:5: type '__SlaIoError' has no method 'put_to' in sla unit 7`**，exit1。当前不是整程序成功。原文上方 cli.rt:94 为第一批时点，以上更新优先。
- GHA native runner 增至71例，moves-disabled45例；本增量单独提交/push 后仍需本分支 GHA，不把第一批绿灯冒充 epoch82 验收。

### epoch82 最终验收

`545f7bccd0c8736b7cdc620b40a46691a971dead` 的 [GHA52511656657](https://github.com/layola13/ocaml-sci/actions/runs/52511656657) **completed/success**。已核对 API head 和完整日志：native71/0、moves-disabled45/0、link20/0、diagnostic19/0、test_sla全量1728/0/0、defcache774/0。该结果不覆盖以下 epoch83 修改。

## 后续批：命名引用 trait 派发（epoch83）

- `impl Piece for &std::io::Error` 与用户 `impl Piece for &Item` 分别暴露两处前端缺口：模板名按首个 `__` 拆分截断 `__SlaIoError` 等类型名；借用参数 body env 只存 pointee，导致方法候选看不到 Ref 形状。
- 模板收集由 receiver signature 提取命名类型，再核对生成名称的完整目标前缀；`&self` 的额外签名层不误作 impl 目标层。命名值允许只读 autoref；借用参数只在派发时恢复真实只读/可变层，避免全局改变 infer_ty。只读不升级可变；let 和 match shadow 清除旧借用元数据、块退出恢复。
- 新增9例：4个真实原生执行（Item 参数/局部借用/值、I/O Error 宏内字符串输出、带双下划线类型的 `&self`、可变参数写回与 shadow 恢复）和5个拒绝门（readonly、let shadow、match shadow、trait ambiguity、冻结返回）。epoch80 对照 **4/5**，epoch83 默认和 `SLA_MOVE=0` 均 **9/0**。I/O 正例使用空文件名得到真实 ENOENT，不依赖外部文件或虚构 Error 值。
- 成对 native/compat 门及跨模块 mangled 类型执行增至 **diagnostic26/0**；views59/0/0、slabob281/0/0、既有新增20例20/0、link20/0。全量仍只 GHA，native runner80例、moves-disabled54例。
- 未修改 bob 再编译已经越过 cli.rt:99，目前首错 **`src/cli.rt:124:10: expected a string, but 's' has type Box<ptr>`**，exit1。最终epoch83编译器复测日志 `/tmp/opencode/sla-review-bob-epoch83.log`；`rig.rt:168 -> &mut Bone` 冻结冲突和其他未闭合项不变；SA、bob源码、proofs 均未动。
- 本批单独提交/push 后需核对 epoch83 GHA；不能将 epoch82 绿灯替代本批验收。

### epoch83 最终验收

`1fcf939833e73b231b1ec7bdeb83e1e33779b490` 的 [GHA52514497074](https://github.com/layola13/ocaml-sci/actions/runs/52514497074) **completed/success**，已核对head与完整日志：native80/0、moves-disabled54/0、link20/0、diagnostic26/0、test_sla全量1728/0/0、defcache774/0。以下 epoch84 不在该绿灯覆盖内。

## 后续批：Box 字符串只读借用（epoch84）

- cli.rt:124 缩减为 `take(&Box<String>)`。只在 Rattle compat 的 `pstr` 参数和显式只读 Ref 内，对终点为 String 的 Box 链构造 Deref，复用现有字符串 `(ptr,len)` 借用；不修改 SA，不把 Box 传入按值 String，不放行 Ref_mut、不接受非字符串 Box，native不变。
- 两个原生执行正例覆盖单层/嵌套Box、重复借用和借用后显式读；三个拒绝例覆盖按值String、可变Ref和Box<i32>。默认和move0各 **5/0**，epoch80对照 **2/3**（其中Box<i32>旧入口也拒绝，但诊断不同）。成对native/compat门加Rc拒绝门后 **diagnostic36/0**；views59/0/0、slabob281/0/0、上一批9例和String2例合计11/0、link20/0。GHA native85/move0 59；全量只GHA。
- 没有扩展到Rc：重复Rc<String>字符串借用探针在现有显式 `&*rc` 路径也产生 `MemoryLeak`，不能仅凭一次exit42放宽。临时 `&Box::new(String)` 与原显式 `&*Box::new(String)` 都被现有资源检查拒绝；本批不冒认临时所有权修复，不删除或压制该门。
- 未改bob复测越过cli.rt:124，最新首错 **`src/cli.rt:132:21: expected a struct/enum value ... in sla unit 8`**，exit1，日志 `/tmp/opencode/sla-review-bob-epoch84.log`。冻结冲突及其它未闭合项保持。下一步缩减 `words!(s, '\n')`，本批提交后独立GHA验收。

### epoch84 最终验收与当前未闭合点

- `bf913ac433144f215e2a80ea240714c823d0a4c6` 的 [GHA52515857364](https://github.com/layola13/ocaml-sci/actions/runs/52515857364) **completed/success**，已核对head与完整日志：native85/0、moves-disabled59/0、link20/0、diagnostic36/0、test_sla全量1728/0/0、defcache774/0。全量仅GHA，SA与bob源码均零改动。
- cli.rt:132已缩减为 `impl Piece for char` 的 `'\n'.put_to(&mut s)`：literal路径先报struct/enum value；显式cast为u32或`let c: char`则报u32无put_to。lexer将char转换为无后缀整数，parser的char类型又直接映射U32，原始类型身份丢失；mono/lower的primitive alias表也没有char。
- bob同时有`impl Piece for u32`与`impl Piece for char`。不能简单添加char为u32的后备别名：有canonical u32 impl时会把字符格式化为数字、缺失原始类型身份时无法安全选择。此项需要保持字符身份的前端设计及字符/u32并存执行差分；本批未实施、不宣称已修。
- 上述GHA证明各批已修路径，不证明bob整程序、全部dyn/alias/drop/macro、真实并行原子/framed或SA小堆问题闭合。禁止放宽`rig.rt:168 -> &mut Bone`冻结、禁止修改bob/SA的边界保持。
