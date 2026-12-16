# ASM 语料回归基线

生成方式（sci 仓只读参考，其 .sa 文件作输入程序，不编译不运行 sci 本身）：

```bash
dune build
python3 tools/corpus_runner.py --sci-root ../sci \
    --suites rosetta,js,support,tests --jobs 4 --timeout 10 \
    --out /tmp/corpus.jsonl --summary /tmp/corpus-summary.json
```

runner 对每例执行 check → build-asm → as → ld → 原生运行并分类，
同时检测生成汇编中的 exit99 响亮桩 extern；`--diff` 另跑解释器比对
退出码与 stdout。无 `@main` 的文件（多为 `@test` 单元）汇编链接后
记 `no_main`，不原生运行。

## 基线（2026-12-16，bear-ocaml-asm 7d2a80e，test 219 passed）

| 语料 | 总数 | ok | check_reject | run_exit | timeout | no_main | asm_fail |
|---|---|---|---|---|---|---|---|
| demos/rosetta | 970 | 961 | 8 | 0 | 1 | 0 | 0 |
| demos/js | 974 | 973 | 0 | 0 | 1 | 0 | 0 |
| demos/support | 65 | 25 | 30 | 10 | 0 | 0 | 0 |
| tests | 750 | 22 | 32 | 35 | 1 | 660 | 0 |

全量 2759 例，4 并行耗时约 160 秒。

## 已知非 ok 项说明

- rosetta/js 各 1 例 timeout：`302_http_server_saasm` 是常驻 HTTP
  服务器 demo，原生运行不退出，属预期。
- rosetta 8 例 check_reject 为预期拒绝型 demo（循环导入、多版本冲突、
  影子定义、契约签名不匹配、裸跨目录导入等），正确拦截。
- support 30 例 check_reject 为预期陷阱夹具；10 例 run_exit 含
  panic 探针（237/227/151）、sys_exit 码探针（44/42）、参数探针（1）与
  jsh 拒绝探针调用桩（99）。dts 两例为 build-js 导出探针、无 `@main`，
  现记 `no_main`（support ok 25、no_main 2、run_exit 8）。
- tests 660 例 no_main 为 `@test` 单元文件，应以 `sa test`（解释器）
  为预言机。35 例 run_exit 已逐例差分标注（2026-12-16，runner
  --diff 现也比对 run_exit 例）：31 例 interp/ASM 退出码与 stdout
  完全一致，均为夹具预期返回值/panic 码（如 k_fixtures 系列、
  asm_hosted_imports 37/42、wasm32 探针 42）；3 例 ASM 段错误
  （build_threshold_013 两例、k13_returns_ptr）为程序自身非法
  解引用，interp 同位置 panic 105/运行时拒绝，非 codegen bug；
  1 例 unit_test_arc_barrier123 线程时序相关，退出码不稳定。
- tests asm_fail 已清零（重复标签修复后 std_prelude_import_surface
  通过）；std_string_macro_surface 性能修复后为 check_reject
  （预期 FnSize 拒绝），不再 timeout。
- tests 1 例 timeout：seg105_indirect_bench ASM 正常退出 0，
  interp 超过 10 秒（基准程序，解释器慢，预期）。
- 桩 extern 残留：rosetta/js 各 14 例含 demo 自声明的契约/探针
  extern 桩（contract_*、ffi_*_probe、handle_open/close 等），
  程序未调用或调用路径不触发；support 残留 bad_* 拒绝探针桩。

## 回归判定

新基线与上表对比：ok 数下降、asm_fail/link_fail 新增、或桩 extern
新增即视为回归；check_reject/run_exit 变化需逐例核对预期。

## interp/ASM 差分普查（2026-12-16，--diff rosetta,js）

1944 例全量差分（退出码 + stdout 比对）：rosetta ok 960 /
check_reject 8 / run_exit 1 / timeout 1；js ok 963 / no_main 9 /
run_exit 1 / timeout 1；**diff_mismatch 0**。

首轮普查发现 3 类不一致（rosetta/js 镜像各一份），已修复：
117 空 native escape 模板 interp 误 panic 102，现与 ASM 同为
no-op（非空仍响亮失败）；184 interp sa_pthread_join 误写 out
格损坏调用方块，按 sci join ABI 改为只回状态 0 不写 out；
301 fallible @main 的 ASM 入口只取 status 丢 payload，
return 1 退出 0，现 status 非零取 status、否则取 payload，
与 interp exit_code_of_result 一致。301 现双路同为 run_exit 1
（本地无 18090 服务，预期 error 路径）；timeout 仍为 302
常驻服务器。
