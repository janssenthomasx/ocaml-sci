# SLA / Rattle 拆分小 demo 快速修复验证需求（2026-12-29）

> 用途：把 Rattle 语法面拆成小 demo，逐个快速修复、验证 SLA 编译器兼容面，直到 bob 整程序 compile+run。
> 约束（用户定版）：bob 源码零改动；不动 SA 编译器（SLA 生成的 SA 文本自由）；`&mut` 返回冻结（只作参数、不逃逸）；不查 Rattle 证明（oracle 一律 `--unproved`）；本地小批量/子集/二分，全量测试走 GitHub Actions（GHA）；正确性优先于速度；兼容降级/证明省略处发显式 warning 带 file:line，默认开、`--quiet` 关，绝不静默吞。

## 1. 目标

- 拆分验证：bob（bndrwe/bob，Rattle 写的 3D 引擎，src 约 35,667 行 .rt + 304 个 .pipe，27 模块）整程序暂时编译不过时，把它的语法逐类拆成独立小 demo（RattleDemos/），每个 demo 只验一类语法/组合形，快速定位、快速修复、快速回归。
- 验收口径：单个 demo 编译通过 + 运行 exit42（预期拒的负例除外）；整程序最终验收为 bob compile+run 冒烟，demo 全通不等于 bob 通，不混报。
- 修复对象是 SLA 编译器，不是 bob：bob 零改动，缺口一律在编译器侧补（兼容映射内建，如 bob `let mut`=SLA `let`、bob `let`=SLA `const`，`@rattle_compat;` 门内，兼容放宽不得泄漏 native 拒绝）。

## 2. 现状（2026-12-29）

- SLA 主线：layola13/ocaml-sci `xiaomao-sla`，epoch81（a235d89，GHA 全绿；以远程现头为准）。
- RattleDemos：97 个 demo，**95 exit42 + 2 预期拒**（54 `&mut` 返回冻结、59 shader 无 cap 响亮拒），0 fail。索引：layola13/slabob 分支 `xiaomao-rattle-demos-20261229` 的 `RattleDemos/README.md`。
- bob 整程序：parse 27/27；首错 `main.rt:278`（模块拼接/宏展开后位置，源文件仅 114 行，须先映射回实际函数/表达式）、warning 约 852–853；compile+run 冒烟未达，直喂复测在跑。
- Rattle oracle：Abreto/rattle-prebuilt build-3237c1496，下载 https://github.com/Abreto/rattle-prebuilt/releases/tag/build-3237c1496 （research preview 未安全审计、只喂可信输入、隔离运行；用法 `rattle build NAME=ROOT --crate-name NAME --output FILE --unproved`）。oracle 无 std，Vec/Option/String 类 demo 无法差分，须注明盲区。

## 3. 残余清单（待拆/待修）

按优先级（bob 实际出现面优先，纯语法补齐靠后）：

1. **demo 100–103 复跑**：残余四项 demo 已在盘、未推/未复跑，不宣称 exit42；先复验再入账。复验序 103 > 100 > 102 ≈ 101。
2. **方法实参位 dyn/impl 强制转换**：实参位把具体类型强制成 `dyn Trait` / `impl Trait` 形未支持。
3. **impl Trait 返回位**：函数返回 `impl Trait` 未支持（参数位已通）。
4. **get_mut(lo..hi) packed 写回**：range 形 get_mut 5 处在 bob 出现，packed 写回未做；另 rig.rt:168 用户定义 `-> &mut Bone` 属 `&mut` 返回冻结真墙候选，只登记不绕过。
5. **候选 demo 104–110**（batch33–37 分流登记）：104 spawn_with_stack/scope 复合面（bob 仅 render.rt:5397 一处）、105 Atomic Vec/Relaxed（AtomicUsize fetch_add 4/load 2，含 Vec<AtomicUsize> 字段形）、108/109 mem/derive/macro 小测、110 array iter enumerate。建 demo 前先核 bob 实际形，不凭计数臆测。
6. **rchunks/windows for-head**：未支持；但 bob windows 11 处零迭代器形（注释+同名用户函数），降纯语法补齐，低优先。
7. **真原子 / spawn join**：现为标量/串行降级 + warning；真原子与 spawn join 未做，降级必须 warning 明示竞态/串行语义，不得冒认等价。

已关闭（不重复建 demo）：.join 9 处全用户自定义、零线程/字符串 join；windows 迭代器形 bob 零使用。

## 4. 流程（每个 demo 一轮，快跑）

1. **拆 demo**：从 bob 实际代码抽最小形（或按残余清单构造），一个 demo 一类语法，编号续排，写进 RattleDemos/ 并登记 README 索引（预期 exit42 或预期拒+原因）。
2. **Rattle oracle 差分**：同形小测试先过 Rattle oracle `--unproved`（禁止查证明），再喂 SLA；oracle 无 std 覆盖不了的注明盲区，不假装差分过。
3. **修编译器**：只改 SLA 前端/lowering（lib/sla），不动 SA 编译器、不改 bob；兼容面一律进 `is_rattle_compat` 门内；`&mut` 返回继续冻结，无法证明的直接拒绝不静默降级。
4. **exit42 验证**：demo 编译+运行 exit42（负例须响亮拒绝+明确报错）；编译过不等于运行时对，须看运行结果。
5. **子集回归**：本地跑相关子集（slabob 子集/原生回归）小批量验证，不跑本地全量；内存紧时降并发串行。
6. **推主线 + GHA**：提交推 `xiaomao-sla` 回读 ref 一致，epoch 顺延；全量测试走 GHA，GHA 全绿才算落地；报 muse 入账计分（小猫自裁修复/合并，muse 只入账）。
7. **回 bob 整程序**：每批 demo 修完直喂 bob 整程序复测首错/warning 数，逐墙推进到 compile+run 冒烟；首错位置须映射回源函数，不报拼接行号充数。

## 5. 纪律

- 秒级：单步约 120s 无产出杀掉诊断，不静默长跑；native only，禁 `--run-file`。
- 数字带口径：机器、构建、二进制日期、DCE/缓存开关；GHA 与本地不混比，Rattle `--unproved` 与带证明不混比。
- 静默错优先于响亮拒绝：发现静默错（编译过但运行时错/泄漏/悬垂）先封堵再扩面；属性/证明标记不许静默吞。
- 每批回报：白话一句+举例、demo 编号与 exit 结果、提交号、GHA 状态、bob 首错/warning 新数；百分比带分母。
