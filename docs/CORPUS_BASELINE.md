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
| tests | 750 | 22 | 30 | 37 | 1 | 659 | 1 |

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
- tests 659 例 no_main 为 `@test` 单元文件，应以 `sa test`（解释器）
  为预言机；37 例带 `@main` 非零退出多为预期失败夹具，待逐例标注。
- tests 1 例 asm_fail 为真实 bug：
  `tests/unit_framework/std_prelude_import_surface.sa` 生成汇编中
  `.Lpa_fail` 标签重复定义，待修。
- tests 1 例 timeout：`std_string_macro_surface.sa` build-asm 超过
  10 秒，待查性能。
- 桩 extern 残留：rosetta/js 各 14 例含 demo 自声明的契约/探针
  extern 桩（contract_*、ffi_*_probe、handle_open/close 等），
  程序未调用或调用路径不触发；support 残留 bad_* 拒绝探针桩。

## 回归判定

新基线与上表对比：ok 数下降、asm_fail/link_fail 新增、或桩 extern
新增即视为回归；check_reject/run_exit 变化需逐例核对预期。
