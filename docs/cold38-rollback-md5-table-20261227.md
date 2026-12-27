# cold38a–e 逐刀失败回退判据与 .o md5 门预期值静态表（2026-12-27，muse99970，未构建）

机读表：`tools/cold38/rollback-md5-table.json`；静态自检：
`python3 tools/cold38/check_rollback_md5_table.py --repo-root .`
基线 cold37 1cde4536，主线写入时 xiaomao-sla d15b5676。现况
MemAvailable 约 0.88GB < 4GB 门（htch-runtime 本体口径），未构建；
内存 ≥4GB 照 RUNBOOK 逐刀 38a→38b→38c(+38d)→38e 开建不等放行。

## .o md5 门预期值口径（先说清）

预期值不是预先算死的常数：每个单元/探针/env 档，candidate 的 .o md5
预期 **等于同轮 baseline 臂实测 md5**（同机、同构建、同输入）。
缺 .o、多 .o、任一不等都是该刀硬失败，只回退该刀、不连坐已过门刀，
并记录首个不等单元/探针/轮次/env 档。md5 全等只证输出字节不变
（epoch 不升），不证计时收益；计时门独立判读。

## 通用门

- preflight：MemAvailable ≥ 4194304kB、ocaml 4.14.1、dune 3.14.0
  现核，不过即 WAIT，不编辑不构建。
- subset8（push_crypto、ai_tool_stream、server_sse、session_asset、
  system_prompt、turn、tool_patch、worktree_wire）：.o md5 须 8/8
  全等，取 r1/r6/r12 三轮共 24 次比较全等。
- 计时：12 轮 baseline/candidate 交错、jobs1、SA_TIMING emit_asm
  中位；中位差 ±1% 内中性，> baseline+1% 负收益整刀回退、不重试
  同形态。子集数字不外推冷编 ≤99s。
- baseline 若拒收某探针，判探针无效先修探针，不判该刀失败。

## 逐刀表

| 刀 | 改动面（越界即回退） | 探针 md5 预期 | env 档 md5 预期 | 中性计时 | 回退触发（任一） |
|---|---|---|---|---|---|
| 38a inline_asm 边去重 | lib/inline_asm.ml recursive_funcs | 4/4 全等（dup_self/mutual_dup/dag_dup/cycle3_dup） | 默认档 subset8 8/8 | 保留记中性 | diff 越界/构建失败或静默约120s/探针或 subset 任一不等/计时>+1% |
| 38b pure_callees 边去重 | lib/emit_asm.ml pure_callees | 5/5 全等（+dup_wide；dag_dup pure={leaf,mid,top}） | 默认档 8/8 | 保留记中性 | 同 38a |
| 38c getenv 上提 | emit_asm 入口读齐+模块 ref 传入，不动 emit_function 签名 | —（以 env 档 subset 为门） | 默认/SA_SLOT_SHARE=1/SA_NO_REGALLOC=1 三档各 8/8（共24次）；计时只测默认档 | 保留记中性 | 任一档任一单元不等=漏传/错传，整刀回退；余同 38a |
| 38d comdat 前缀（随 38c） | comdat 前缀无分配比较，保留严格长于守卫 | — | SA_COMDAT_HELPERS=1 档 8/8，须可独立于 38c 剥离 | 仅随刀，默认档收益≈0 | 守卫被丢/该档任一不等/不可独立剥离 |
| 38e loop_bonus 单遍 | lib/emit_asm.ml loop_bonus_at | 3/3 全等（loop_back/loop_nested/fwd_only） | 默认档 8/8 | **回退**（语义论证最重） | 前置证明不成立（label 唯一+无绕 Referee.verify 直达点，缺一不编辑）/余同 38a/计时中性或负收益 |

批末：五刀逐刀过门后 test_sla 全量 + commit/push/readback 报 muse
入账；AO-AV 不碰，核心优先、demos 暂停，--run-file 禁用。
