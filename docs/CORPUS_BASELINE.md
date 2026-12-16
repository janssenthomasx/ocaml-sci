# ASM 语料回归基线

生成方式（sci 仓只读参考，其 .sa 文件作输入程序，不编译不运行 sci 本身）：

```bash
dune build
python3 tools/corpus_runner.py --sci-root ../sci \
    --suites rosetta,js,support,tests --jobs 4 --timeout 10 --diff \
    --out /tmp/corpus.jsonl --summary /tmp/corpus-summary.json < /dev/null
```

runner 对每例执行 check → build-asm → as → ld → 原生运行并分类，
同时检测生成汇编中的 exit99 响亮桩 extern；`--diff` 另跑解释器比对
退出码与 stdout。无 `@main` 的文件（多为 `@test` 单元）汇编链接后
记 `no_main`，不原生运行也不跑解释器。注意分类口径：
`diff_mismatch` 状态只计「原生退出 0 但 interp 不一致」；原生非 0
或 interp 超时的差异只留在 JSONL 的 `diff` 字段，须分层计数
（见下「差分分层」）。runner 退出码仅在 asm_fail/link_fail/
diff_mismatch 新增时为 1，退出 0 不等于与基线一致。

## 基线（2026-12-17，bear-ocaml-asm 09f8e75，test 346 passed）

运行元数据：sci `0c87be05`（main，干净）；OCaml 4.14.1、dune 3.14.0、
GNU as/ld 2.42、x86_64、4 核；jobs 4、每阶段 timeout 10s、`--diff`
四 suite 全量、stdin 关闭；18090/18091 跑前跑后均无监听；
全量 2759 例耗时 215.2s，runner 退出码 0。JSONL sha256
`c9cb5f6695e1c990760cc4a0e1cd290eb7f9de9423c720dfa1dcfa3f817b4320`
（/tmp/corpus-20261217.jsonl，临时文件不入仓）。

| 语料 | 总数 | ok | check_reject | run_exit | timeout | no_main | asm_fail | link_fail | diff_mismatch | 含桩例 |
|---|---|---|---|---|---|---|---|---|---|---|
| demos/rosetta | 970 | 960 | 8 | 0 | 2 | 0 | 0 | 0 | 0 | 14 |
| demos/js | 974 | 963 | 0 | 0 | 2 | 9 | 0 | 0 | 0 | 14 |
| demos/support | 65 | 25 | 30 | 8 | 0 | 2 | 0 | 0 | 0 | 5 |
| tests | 750 | 22 | 32 | 35 | 1 | 660 | 0 | 0 | 0 | 1 |

### 与 2026-12-16 基线的差（口径桥 + 代码变化）

旧表（7d2a80e、219 tests）是复合口径快照：js ok 973/no_main 0
为 no_main 分类引入前口径，support 行未含 dts 两例重分类。
按现行口径、零代码变化推算应为 rosetta ok 960/run_exit 1/
timeout 1，js ok 963/run_exit 1/timeout 1/no_main 9，support
ok 25/run_exit 8/no_main 2，tests 与旧表同。此后代码变化只有
一处影响本表：http retry 落地（interp c783581、ASM 5ac2477，
按 sci httpRequestExec：429/5xx/传输错误重试 5 次，退避
1/2/4/8/16s）使 301 由 run_exit 1 变为 timeout（见下）。
其余计数与推算逐项相同，无回归。

### 差分分层（JSONL `diff=true` 共 6 例）

被差分例 = 原生跑完且跑了 interp 的例（ok + run_exit +
seg105 interp 超时）；check_reject/no_main/原生 timeout 未差分，
tests 660 例 no_main 的 `@test` 单元不在差分覆盖内。
6 例 diff=true 全部为已知项：

- support `jsh_reject_ctor_ns`：ASM 调用 bad_ctor 桩 exit 99，
  interp 拒绝 exit 1，预期探针差异。
- tests 3 例 ASM 段错误（build_threshold_013 两例 interp
  exit 233、k13_returns_ptr interp exit 1）：程序自身非法
  解引用，非 codegen bug。
- tests `seg105_indirect_bench`：ASM exit 0，interp 超 10s
  （基准程序，解释器慢，预期），记 timeout(stage=interp)。
- tests `unit_test_arc_barrier123`：本轮 ASM exit 80/stdout 1、
  interp 超时；线程时序例，退出码不稳定（正确时返回 3），
  属抖动项，单例复跑记分布，不作回归判据。

### http 301/302 与 panic 退出码（重点核对）

- rosetta/js 各 2 例 timeout(stage=run)：302 常驻 HTTP 服务器
  不退出（预期）；301 客户端本地无 18090 服务，http retry
  退避合计 31s 超过每阶段 10s 上限，原生阶段超时、interp
  未跑。单例复核（rosetta 301，jobs 1、timeout 60、--diff）：
  双路同为 run_exit 1、stdout 同为 error、diff=false，总耗时
  62.1s（每路约 31s），非挂死、非双路不一致。301 在头条
  基线记 timeout 属 retry 语义落地后的预期变化；若 18090
  有服务在听则翻 ok，属环境依赖。
- panic 退出码（128+(code&0x7f)，a628a07）双路一致未漂移：
  support panic 探针 237/227/151、sys_exit 44/42、参数 1；
  tests k10 panic 135、rust_core 128、std_smoke 209 等
  run_exit 例除上述 3 例段错误与 barrier 外 interp/ASM
  退出码与 stdout 全部一致。

## 已知非 ok 项说明

- rosetta 8 例 check_reject 为预期拒绝型 demo（循环导入、多版本冲突、
  影子定义、契约签名不匹配、裸跨目录导入等），正确拦截。
- support 30 例 check_reject 为预期陷阱夹具；8 例 run_exit 含
  panic 探针（237/227/151）、sys_exit 码探针（44/42）、参数探针（1）与
  jsh 拒绝探针调用桩（99）；dts 两例为 build-js 导出探针、无 `@main`，
  记 `no_main`。
- tests 660 例 no_main 为 `@test` 单元文件，应以 `sa test`（解释器）
  为预言机。35 例 run_exit 中除 3 例段错误与 barrier 抖动外，
  interp/ASM 完全一致，均为夹具预期返回值/panic 码。
- tests asm_fail/link_fail 均为 0；std_string_macro_surface 为
  check_reject（预期 FnSize 拒绝），本轮耗时 8.9s 接近 10s
  上限，属裕量观察项。
- 桩 extern 残留：rosetta/js 各 14 例含 demo 自声明的契约/探针
  extern 桩（contract_*、ffi_*_probe、handle_open/close 等），
  程序未调用或调用路径不触发；support 5 例 bad_* 拒绝探针桩；
  tests 1 例。桩名集合与旧基线相同，无新增。

## 回归判定

与上表对比：asm_fail/link_fail/diff_mismatch 新增、diff=true
例数增加、桩名新增即视为回归；ok 下降须先扣除口径重分类
（no_main/预期 run_exit/timeout，如 301）再判；
check_reject/run_exit/timeout 例名集合变化（同数换例也要查）
与 run_exit 内退出码变化须逐例核对。抖动项（barrier、302
端口、301 环境）单例 jobs 1 复跑，不进头条判据。

## 历史：interp/ASM 差分普查（2026-12-16，--diff rosetta,js）

1944 例全量差分（退出码 + stdout 比对）：rosetta ok 960 /
check_reject 8 / run_exit 1 / timeout 1；js ok 963 / no_main 9 /
run_exit 1 / timeout 1；**diff_mismatch 0**。

首轮普查发现 3 类不一致（rosetta/js 镜像各一份），已修复：
117 空 native escape 模板 interp 误 panic 102，现与 ASM 同为
no-op（非空仍响亮失败）；184 interp sa_pthread_join 误写 out
格损坏调用方块，按 sci join ABI 改为只回状态 0 不写 out；
301 fallible @main 的 ASM 入口只取 status 丢 payload，
return 1 退出 0，现 status 非零取 status、否则取 payload，
与 interp exit_code_of_result 一致。301 当时双路同为 run_exit 1
（http retry 落地前）；retry 落地后 301 头条记 timeout，
单例长 timeout 复核双路仍一致（见上）。
