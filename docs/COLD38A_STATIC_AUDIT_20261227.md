# cold38a 静态审计：影响面与回退点（2026-12-27 09:0x CST，muse99439，未构建）

小节名：**cold38a inline_asm call 边去重**（cold38 首刀）。
基线：主线 xiaomao-sla=f87a4d48（epoch 31，test_sla 1389/0/0）；
`lib/inline_asm.ml` blob 2afd5790、md5 99358d5b，与 cold37 1cde4536
本地树同文件 md5 一致，`lib/emit_asm.ml` md5 7bdde4aa 两处亦一致，
故本地树全仓 grep 可作 f87a4d48 口径。现况：htch-runtime
MemAvailable 约 0.45GB < 4GB 门，未编辑源码、未构建；本件为
不需构建的静态审计，内存达 4GB 照 RUNBOOK-cold38.md 开建 38a。

## 将改文件（只许一处）

- 只许 `lib/inline_asm.ml:103-122` `recursive_funcs` 内：新增
  stamp 表（callee -> last_caller），Call 分支（:117-119）命中
  `defined` 时同 (caller, callee) 已记则跳过 `add edges/redges`。
- 不许动：`defined` 建表（:106-108）、Kosaraju 两遍（:123-166）、
  `edges/redges` 结构、`prepare`（:168-194）及任何其他文件。
  编辑后 diff 越出 `recursive_funcs` 即整刀回退重做（判据见
  cold38a-probe-rollback-20261227.md，sha256 a630408c…）。

## 调用方清单（逐项核对，全仓 grep `Inline_asm.`，排除 _build）

`recursive_funcs` 本身无外部调用方：全仓仅定义 :103 与
`prepare` 内 :192 `recursive = recursive_funcs m` 一处调用。
`Inline_asm.` 外部引用共 53 处、只落两个文件：

| 调用方 | 位置 | 用法 | 38a 影响 |
|---|---|---|---|
| lib/emit_asm.ml | :143211 `emit_asm` 入口 | `SA_NO_INLINE` 未设时 `Inline_asm.prepare m`，每模块一次 | 唯一生产入口；prepare 签名/plan 类型不变，零改动 |
| lib/emit_asm.ml | :2239 `emit_function` | `Inline_asm.expand_function plan fsig` 逐函数展开 | 只经 plan.recursive 间接受影响（见下） |
| lib/emit_asm.ml | :143992 | `Inline_asm.profile_line plan` | 只读计数器，与 recursive 集无关 |
| test/test_sci.ml | 50 处（:34889 起 inline 段） | `prepare`/`is_inlineable`/`expand_function` | 行为不变预期；批末 test_sla 全量 + 本段随 GHA 全量覆盖 |
| bin/main.ml、lib/compile.ml、lib/sla/* 等其余 77 个 .ml/.mli | — | 无 `Inline_asm.` 引用（grep 全仓核） | 零影响 |

`plan.recursive` 的唯一消费者是 `lib/inline_asm.ml:613`
`expand_function` 内 `caller_recursive`，下游只两处：
:615 递归 caller 的 added 预算封顶 128、:616 depth2 关闭
（另 :1004 site_stack_recursive 拒绝亦读 caller_recursive）。
即 recursive 集若变，唯一可观测后果是递归 caller 的内联
预算/depth2/栈拒绝——正是探针 dup_self/mutual_dup/cycle3_dup
与 subset8 .o md5 门要打的面，无其他隐藏消费者。

## 不变式逐项核对

1. caller 唯一且扫描连续：`defined` 以 fname 为键
   `Hashtbl.replace` 建表（:107-108），同名 sig 后者覆盖，
   键唯一；:112 `Hashtbl.iter` 每 caller 的内层 for 循环
   一次扫完其全部 inst（:114-121），同 caller 不会重入。
   故 stamp=callee->last_caller 足以判同 (caller,callee)
   重复，与 Hashtbl.iter 的 caller 顺序无关。
2. 边集合不变：跳过的只是已存在的同 (caller,callee) 边，
   edges/redges 的集合语义与去重前相同；Kosaraju 两遍
   （:123-166）均有 visited/comp 守卫，SCC 集合对边表
   顺序与重复不敏感；单点自边判定 :160-163 `List.mem`
   在去重后仍成立（自边首条保留）。
3. 输出字节不变预期：recursive 集不变 ⇒ :613-616、
   :1004 判定不变 ⇒ expand 结果不变 ⇒ .o 应字节一致，
   epoch 不升。此为预期、非已证：以 subset8 .o md5 8/8
   （r1/r6/r12）+ 4 探针双臂 md5 4/4 为硬门实证。
4. 内存/分配：新增一张 cap 同量级 stamp 表（cap 公式
   :104，64..8192），prepare 期一次性、plan 不持有，
   recursive_funcs 返回后即释放；省下的是重复边的
   cons 与两遍 SCC 的重复遍历。计时中位 ±1% 内记中性
   可留、> baseline+1% 整刀回退（口径已写死于探针件）。

## 回退点（任一命中只退 38a，不连坐）

- 编辑期：diff 越出 recursive_funcs / 触其他文件 → 整刀
  回退重做，不进构建。
- 构建期：candidate -j1 构建失败或单步静默约 120s →
  记录后回退，不叠 38b。
- 语义门：4 探针任一 .o md5 不等（先查 cycle3_dup/
  mutual_dup/dup_self 的 SCC，再查 dag_dup 误判递归），
  或 subset8 任一单元任一轮 md5 不等 → 回退 38a，记录
  首个不等探针/单元，不带病叠刀。
- 计时门：12 轮交错 jobs1 SA_TIMING emit_asm 段中位
  > baseline+1% → 回退且不重试同形态；±1% 中性保留。
- 回退动作本身：38a 为单文件单函数 diff，回退 = 还原
  lib/inline_asm.ml 至 blob 2afd5790 后重跑 subset8
  md5 门确认回到 baseline；无数据迁移、无 epoch 变更，
  回退无残留。已过门的其他刀（若有）不受影响。

AO-AV 不碰；SLA 核心优先、demos 暂停；--run-file 禁用；
全量测试走 GHA，本地子集二分。
