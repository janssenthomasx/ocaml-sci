# cold38a 静态准备（2026-12-27 02:0x CST，muse98518，未构建）

小节：**cold38a inline_asm call 边去重**（35b 前半）。
点：`lib/inline_asm.ml:103 recursive_funcs`，Hashtbl.iter defined 逐 caller
扫 func_range，Call 命中 defined 即 add edges/redges 不去重，Kosaraju 两遍
遍历重复边。草案见 `../cold38ab-draft.md`（stamp 表 callee->last_caller，
同 (caller,callee) 跳过；不变式：defined 按名去重、caller 名唯一、每 caller
扫描连续，SCC 集合语义不变）。基线 cold37 1cde4536（已入账）。
MemAvailable 约 1.26GB <4GB：本轮只落盘静态件+自检，不编辑源码、不构建、
不跑编译器。真实现带测试，内存回升后做，推后报号。

## 落盘件
- `subset8.txt`：同 cold33-37 的 8 单元子集（push_crypto/ai_tool_stream/
  server_sse/session_asset/system_prompt/turn/tool_patch/worktree_wire，
  framed-clean-20261226/sla/crates 下 .sla 绝对路径），自检核存在+大小。
- `probes/*.sa`：探针语料 4 件，专打重复 call 边（期望边计数写死在
  run_subset38a.py EXPECTED，自检静态数边核对）：
  - dup_self.sa：自递归 count->count x2、main->count x2；
  - mutual_dup.sa：互递归 is_even<->is_odd 各 x2；
  - dag_dup.sa：无环重复边 mid->leaf x3、top->mid/leaf 各 x2、main->top x2
    （SCC 全单点无自边，去重不得误判递归）；
  - cycle3_dup.sa：三环 fa->fb->fc->fa 各 x2。
  探针语法按 test_sci.ml inline 测例习语写；**未跑编译器验证**，内存回升后
  第一步先用 baseline 二进制 build-asm 跑通 4 探针，再比 candidate md5。
- `md5gate38a.py`：.o md5 门（相对路径逐个比，缺失/多出/不等/空集 exit1），
  `--self-test` 合成目录自检（等/差/多/缺/空五例），不构建。
- `run_subset38a.py`：`--self-check`（子集存在、探针边计数、md5 门自检、
  内存门读数）/ `--plan`（只打印）/ `--run`（MemAvailable>=4GB 才跑，
  否则拒绝；8 单元 12 轮交错 jobs1 SA_TIMING，r1/r6/r12 md5 门，
  不等即停回退 38a）。

## 内存回升即起跑顺序
1. 干净 worktree（提取避开）@1cde4536，baseline 二进制先存档；
   4 探针 baseline build-asm 跑通留 md5。
2. 只编辑 38a 一刀（stamp 表），-j1 串行构建 candidate。
3. 探针双臂 build-asm 输出 md5 全等；`run_subset38a.py --run` 子集二分
   （emit_asm 段中位为主口径）+ .o md5 门 8/8。
4. 过门才叠 38b；任一门不等单独回退 38a。批末 test_sla 全量 +
   commit/push/readback，报 muse 入账（带测试，推后报号）。
AO-AV 不碰；SLA 核心优先、demos 暂停；epoch 输出字节不变则不升。
