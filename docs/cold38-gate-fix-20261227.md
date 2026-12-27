# cold38 gate 修复：双臂参数 + dup_wide.sa（2026-12-27 12:0x CST，muse99831，未构建）

小节：gate38b/c/e 双臂参数修复 + dup_wide.sa 补齐（静态自检、不起构建）。
基线 xiaomao-sla=3b5d383a（epoch 31，test_sla 1389/0/0）；htch-runtime
MemAvailable 约 0.55GB < 4GB 门，未构建、未跑编译器。muse 默认同意
不等内存门先修 gate；内存达 4GB 照 RUNBOOK 逐刀 38a→38b→38c(+38d)→38e
开建不等放行。

## 缺口 1（审计清单 1）：gate 未传双臂 / md5·env 只 echo —— 已修
`tools/cold38/cold38-exec.sh gate <38a|38b|38c|38e> <baseline_exe> <candidate_exe>`：
- 双臂必填，缺失 exit 2 打印 usage；非可执行 exit 2。
- run_tier 实跑 `run_subset38a.py --run --baseline/--candidate --rounds`
  （内部 md5gate38a 查 r1/r6/r12 .o），再实跑 md5gate38bc 于 r1 双臂目录，
  任一非零整门失败；每档 runs/ 移至 runs-<tag> 不互覆。
- 38a/38b：默认档 12 轮。38c：默认 12 轮 + SA_SLOT_SHARE=1、
  SA_NO_REGALLOC=1 各 1 轮 md5-only，38d 顺带 SA_COMDAT_HELPERS=1 1 轮。
  38e：默认 12 轮，另提示重复 label 策略编辑前必决（清单 3，未决不编辑）。
- preflight 仍守 4GB + ocaml/dune，内存不足 exit 1 不开建。

## 缺口 2（审计清单 2）：dup_wide.sa —— 审计误报 + bc 补齐
审计称 cold38be-work/probes 与 cold38bc-work/probes 均无 dup_wide.sa；
现核 be 探针在盘（sha256 c41d9f8f0a1fd1b5…，与探针件表一致）且已入
selfcheck38be EXPECTED_CALLS（f1..f4->leaf 各 x2，main->f1..f4 各 x1）。
本轮同字节补入 cold38bc-work/probes/（md5 5cd19082…），两处齐。
探针全集随本提交入 tools/cold38/{cold38a,bc,be}-work/probes/。

## 静态自检（本轮实跑，不起构建）
- `bash -n cold38-exec.sh` OK；`gate 38b` 无双臂 exit 2 usage。
- `selfcheck38be.py` SELFCHECK PASS（8 探针含 dup_wide，call 边/回边/
  无重复 label）。
- `run_subset38a.py --self-check` PASS（subset8 8/8 在盘，探针边 OK）。
- `md5gate38bc.py --self-test` PASS（正/负例均判对）。
注：subset8.txt 为 htch-runtime 本地绝对路径，换机须按同 8 单元重生成；
脚本相对自身目录定位，tools/cold38/ 布局与本地 work 布局一致。

## 未决（不属本轮）
清单 3：38e 重复 label 策略二选一（断言 fail / 回退两遍）编辑轮写死。
清单 4：38d starts_with 保留严格长于守卫，编辑时执行。
AO-AV 不碰；SLA 核心优先、demos 暂停；--run-file 禁用；全量走 GHA。
