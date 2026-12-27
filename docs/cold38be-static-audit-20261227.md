# cold38b–38e 静态审计：逐刀调用方清单、回退开关、验证命令预检（2026-12-27 11:0x CST，muse99699，未构建）

小节名：**38b pure_callees call 边去重 → 38c getenv 上提 →
38d comdat 前缀顺带 → 38e loop_bonus 单遍**，每刀同三项：
调用方清单 / 回退开关 / 验证命令预检。
基线：主线 xiaomao-sla=8b69f3f2（docs only，父 f87a4d48，epoch 31，
test_sla 1389/0/0）；本地树 framed-b-20261226/repo @f87a4d48，
`lib/emit_asm.ml` md5 7bdde4aa、`lib/inline_asm.ml` md5 99358d5b，
与 38a 审计（8b69f3f2）同口径，故全仓 grep 可作主线口径。
现况：htch-runtime MemAvailable 约 0.36–0.38GB < 4GB 门，
未编辑源码、未构建、未跑编译器；ocaml 4.14.1 / dune 3.14.0 现核就绪。
探针/回退判据上位件：cold38be-probe-rollback-20261227.md（08:0x，
muse99276）与 RUNBOOK-cold38.md，本件补调用方与命令预检，不改判据。
内存达 4GB 照 RUNBOOK 逐刀开建，不等放行。

## 38b pure_callees call 边去重

### 调用方清单（全仓 grep `pure_callees`，排除 _build）
`pure_callees` 是 `emit_asm` 内局部表，无外部调用方、无 .mli 暴露：
| 位置 | 用法 | 38b 影响 |
|---|---|---|
| lib/emit_asm.ml:143398 | 建表（mode<>Runtime 才填，143399） | 编辑点所在块 |
| lib/emit_asm.ml:143402-143449 | callers 收集 + impure 逆向传播 + pure 填表 | stamp 只加在 Call cons 处（143419-143426）；candidate/find_sig 判定与 `Hashtbl.mem impure` 守卫不动 |
| lib/emit_asm.ml:143510 | 以 `~pure_callees` 传 `emit_function`（定义 :2233） | 签名/类型不变，零改动 |
| lib/emit_asm.ml:2499 | 唯一消费者：callee_cache 内 `cs_preserve_all \|\| (has_body cs && Hashtbl.mem pure_callees func)`，决定 pin 保留豁免 | pure 集若变，唯一可观测后果是该豁免误判——正是 dag_dup/dup_wide pure 集探针 + subset8 .o md5 门要打的面 |
| lib/emit_asm.ml:1377 | 注释提及 | 无 |
| test/、bin/、其余 lib | 无引用（grep 全仓核） | 零影响；批末 test_sla 全量走 GHA 覆盖 |

不变式：同 (caller,callee) 重复边在 callers 列表里只是重复 cons，
impure 传播（143430-143444）有 `Hashtbl.mem impure` 守卫，
集合语义对重复不敏感；stamp 间隔改写时重新 cons 一份重复，
只少去重、不改 pure 集。输出字节应不变，epoch 不升（预期，
以 md5 门实证）。此为 BEAR 后端文件，落地后同步 BEAR 说明。

### 回退开关
无运行时开关（不新增 env，默认路径即改后路径）。回退 = 还原
`lib/emit_asm.ml` 该块至基线 blob 后重跑 subset8 md5 门确认回
baseline；单刀单文件 diff，无数据迁移、无 epoch 变更，不连坐
已过门刀。触发判据见探针件 38b 表（md5 任一不等 / 计时中位
> baseline+1% / diff 越界）。

### 验证命令预检（本轮实跑，不起构建）
- `bash -n cold38-exec.sh` OK；`md5gate38bc.py --self-test` PASS；
  `selfcheck38be.py` PASS（探针 call 边/回边/无重复 label 静态核）。
- **预检缺口 1**：`cold38-exec.sh gate 38b|38c|38e` 调
  `run_subset38a.py --run` 未传 `--baseline/--candidate`，
  该脚本 assert 必失败（run_subset38a.py:85）；且 gate 分支对
  .o md5 与 38c env 矩阵只 echo 不执行。开建前须先修 gate：
  传双臂 exe 路径、md5gate38bc 实跑、38c 三档 env 实跑，
  否则「过门」无证据。修 gate 不需构建，可在内存门前做。
- **预检缺口 2**：探针件 38b 表列 dup_wide.sa，磁盘上
  cold38be-work/probes/ 与 cold38bc-work/probes/ 均无此件
  （be 有 cycle3/dup_self/fwd_only/loop_back/loop_nested/
  mutual_dup 6 件；bc 有 cycle3/dag_dup/dup_self/mutual_dup 4 件）。
  开建 38b 前补 dup_wide.sa 并入 selfcheck，或删表行改口径，
  二选一写死，不临场。

## 38c getenv 上提

### 调用方清单（`lib/emit_asm.ml` 内 Sys.getenv_opt 共 30 处）
| 类 | 位置 | 现况 | 38c 影响 |
|---|---|---|---|
| 模块顶层（进程启动读一次） | :104 SA_HEAP_MB、:613 SA_IMM32_MOV、:624 SA_REGALLOC/SA_CS_PRESERVE、:625 SA_ALLOC_DIE、:626 SA_MEMCPY_CALL、:1735 SA_ZERO_ELIDE、:1736 SA_PANIC_STUB、:1935 SA_MOVE_ELIDE、:1936 SA_MOVE_ELIDE_DEBUG | 已是单次读 | 不动；注意 bin/main.ml:3476-3493 `--strip` 靠 re-exec 让顶层重读，上提不得把 per-function 开关改成顶层缓存而破坏此路径 |
| emit_asm 入口 per-module | :143210 SA_NO_INLINE、:143215 SA_PROFILE、:143224 SA_NO_ALLOC_INLINE、:143229 SA_NO_FLUSH_ELIDE、:143234 SA_NO_MODIFY_INLINE、:143239/143242 SA_NO_ALLOC_ST_INLINE/SA_ALLOC_ST_INLINE、:143249 SA_ALLOC_ST_CENSUS（经 alloc_st_census_on ref 先例） | 每模块一次，已上提形态 | 新上提点仿此：入口一次读齐 per-sig/per-function 开关 |
| per-sig（List.iter m.sigs 内） | :143382 SA_CONST_COMDAT+SA_REGALLOC、:143469 SA_COMDAT_HELPERS、:143470 SA_NO_COMDAT_HELPERS、:143485 SA_COMDAT_ALL_SLA、:143495 SA_FUNCTION_SECTIONS、:143507 SA_RET_VOID | 每 sig 重复 getenv | 改直引入口 let；:143507 另写 Sa_regalloc.ret_void ref，赋值时序不变 |
| per-function（emit_function 内） | :2084 SA_MOVE_ELIDE_FW、:2118 SA_MOVE_ELIDE_DLOCAL、:2166 SA_MOVE_ELIDE_ZFILL、:2246 SA_REGALLOC、:2736 SA_NO_REGALLOC、:2789 SA_PIN_CENSUS、:2976 SA_SLOT_SHARE | 每函数（move_elide 四处为每站点）重复 getenv | 经模块 ref 传入（仿 alloc_st_census_on），不动 emit_function 签名；ref 必须在 emit_asm 入口重读，禁止顶层缓存 |
| 其他文件 | constprop_asm/flattener/inline_asm/interp/obj_encode/referee/sa_regalloc 等各有 getenv | 非本刀 | 不动；sa_regalloc.enabled() 已由入口 :143222 读一次 |

putenv 全仓核（grep `putenv` lib+bin）：仅 bin/main.ml 五处——
:1559-1564/:2410-2415/:3117 SLA_DEFCACHE（与 emit 开关无关）、
:3369 SA_PROFILE=1、:3480 `--strip` re-exec 前 set 密度开关。
**lib/ 内零 putenv**，emit 期间无人改 env，上提不变式成立；
SA_PROFILE 在 emit 前 putenv，入口读（:143215）已覆盖，
新上提同理必须在入口读、不得提前到顶层。

### 回退开关
开关本身即回退面：SA_SLOT_SHARE / SA_NO_REGALLOC /
SA_COMDAT_HELPERS 等语义与默认值一律不动，用户 env 行为不变。
代码回退 = 还原 emit_asm.ml 入口 let + per-sig/per-function
直引/ref 至基线，三档 env md5 门（默认 / SA_SLOT_SHARE=1 /
SA_NO_REGALLOC=1）任一不等整刀回退，38d 顺带一并退。

### 验证命令预检
同 38b 缺口 1：gate 脚本对三档 env 只 echo。开建前修 gate
实跑三档 subset8 .o md5 8/8 + 38b 探针默认档顺带；
计时二分只测默认档（口径已写死于探针件）。

## 38d comdat 前缀顺带（不单独成刀）

### 调用方清单
`pre` 为 :143472-143475 局部闭包，唯一调用方是同处
:143476-143485 的六个前缀判定（__sla_deepcopy_/vcopy_/
release_/reldup_/move_/relelems_ + __sla_ 全量档），
结果只喂 `comdat` 布尔（:143467），下游 :143497 pushsection
与 :143531 popsection。无其他文件引用。改法：String.sub
分配改无分配逐字比较；`String.starts_with ~prefix` 在
OCaml 4.14 stdlib 存在且仓内已有用例（lib/obj_parse.ml:138），
编辑时可直接用。注意现行 `pre` 要求严格长于前缀
（`String.length n > String.length p`），starts_with 允许
等长——fname 恰等于前缀（如 "__sla_" 本身）时语义差一位，
改时须保留长度守卫或证明等长名不存在，md5 门
（SA_COMDAT_HELPERS=1 档）抓不到不存在的等长名，此点靠
编辑期守卫不靠门。

### 回退开关
SA_COMDAT_HELPERS=1 才启用、SA_NO_COMDAT_HELPERS 存在即关、
SA_COMDAT_ALL_SLA=0 关全量档——三开关不动。默认 env 下
`comdat` 短路（:143469 先判开关），pre 不执行，默认路径
收益≈0，不宣称计时收益。回退只退 pre 改动，不连坐 38c
（除非同刀 md5 门定位不清，见探针件）。

### 验证命令预检
SA_COMDAT_HELPERS=1 档 subset8 .o md5 8/8（只验字节不计时），
gate 修订时与 38c 三档一并实跑（缺口 1 同）。

## 38e loop_bonus 单遍

### 调用方清单（全仓 grep `loop_bonus`，只落 lib/emit_asm.ml）
| 位置 | 用法 | 38e 影响 |
|---|---|---|
| :2350-2395 loop_bonus_at | 编辑点：两遍（label_idx 建表 + 回边 intervals）改单遍边建边查 | 见下不变式风险 |
| :2402-2403 alloc_st_selected | in_loop 判定 | bonus 数组若变，alloc_st 内联选择变 |
| :2420/:2426 use/bump_br | cur_bonus 累加进 info.loop_bonus | 同上 |
| :2531-2532 | 每 inst bonus 取值 | 同上 |
| :2299/:2752/:3019 | pin 排序 rank/score（loop_bonus 封顶 64 计入） | bonus 变 ⇒ pin 选择可能变 ⇒ .o 字节变，md5 门可抓 |
| test/、bin/、其余 lib | 无引用 | 零影响 |

**不变式风险（本刀核心，编辑前必决）**：现行两遍中
label_idx 以 `Hashtbl.replace` 建表（:2354），重复 label
取**末次**位置；单遍边建边查时回边只能看到**已扫过**的
label，重复 label 取首次、且前向跳转（label 在后）查不到
——但 add_interval 只收 j<i 的回边（:2359），前向 label
本就不成区间，故单遍对无重复 label 的函数与两遍等价。
等价前提 = 函数内 label 唯一。核查结果：
- Referee 拒重复 label：lib/referee.ml:1568-1569
  Trap.Duplicate_label，verify 全模块跑。
- bin/main.ml 五处 Emit_asm.emit_asm（:456/:1391/:1471/
  :1852/:2160）同函数内均先 Compile.verify（:413/:1390/
  :1441/:1850/:2159，逐处核），生产路径无绕过。
- test/test_sci.ml 175 处直调 emit_asm 多数不经 verify，
  但那是测试直构模块；若某测试故意喂重复 label，
  单遍会改其 bonus——批末 GHA 全量 test_sla 覆盖，
  红了即定位，不静默。
- 结论：单遍可做，但编辑时加唯一性断言更稳——单遍扫到
  已存在 label 时保留两遍语义（记录重复、回退旧路径）
  或直接 fail；二选一在编辑轮写死，不靠 md5 门兜底
  （subset8/探针无重复 label 语料，门抓不到）。

### 回退开关
无运行时开关。回退 = 还原 :2350-2395 至基线两遍形态；
触发：探针（loop_back/loop_nested/fwd_only）或 subset8
md5 任一不等、计时中位 ±1% 内（38e 中性即回退，与
38b/38c 中性可留不同，探针件已写死）、>baseline+1%。

### 验证命令预检
selfcheck38be 本轮 PASS（loop_back/loop_nested/fwd_only
回边计数静态核）；gate 缺口 1 同 38b（双臂参数未传）。
fwd_only 探针专打前向跳转不成区间，单遍等价的关键探针，
baseline 若拒收先修探针不判刀失败（探针件通用条）。

## 开建前清单（内存门前可做，不需构建）
1. 修 cold38-exec.sh gate 38b|38c|38e：传 --baseline/--candidate、
   md5gate38bc 实跑、38c 三档 + 38d 一档 env md5 实跑。
2. 补 dup_wide.sa 入 cold38be-work/probes/ + selfcheck，
   或删探针件表行改口径。
3. 38e 重复 label 策略二选一写死（断言 fail / 回退两遍）。
4. 38d pre 改 starts_with 时保留严格长于守卫。
内存达 4GB 后照 RUNBOOK 逐刀 38a→38b→38c(+38d)→38e，
每刀子集二分 + .o md5 门，落地 commit/push/readback 报 muse 入账；
38b 落地后同步 BEAR。AO-AV 不碰；SLA 核心优先、demos 暂停；
--run-file 禁用；全量测试走 GHA，本地子集二分。
