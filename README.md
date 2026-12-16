# ocaml-sci

用 OCaml 重构的 SA（Safe ASM）编译器核心。SA 不是给人类手写的语言，
而是一条指令流的物理验证协议：扁平指令数组 + 五符号所有权契约
（`= & ^ ! *`）+ O(1) 位掩码 Referee 线性验证，多前端（SLA/手写/LLM）
汇入同一 IR，经验证后发码为原生可执行文件或 WASM。

本工程以 sci 仓库（Zig 实现）为规格基线，深入阅读了 sci 源码
（`src/common`、`src/flattener`、`src/referee`+`src/verifier`、
`src/interp`、`src/sab`、30 个 CLI 命令）与 sala 帮助文档
（25 章），从零用 OCaml 实现了核心流水线：

```
.sa 文本 ─► Flattener ─► 扁平 IR ─► Referee ─► ASM 发码（x86-64）
                                    └───────► 解释器（sa run / sa test）
.sab 二进制 ──（Phase 3，规格已确认，待实现）
```

**方向已定（2026-12）：只做 ASM 目标平台，先基础语法、后 sa_std 推广。**
JS/LLVM/WASM/C 后端冻结为响亮报错桩；SAB 互通待 Phase 3。

## 构建与使用

依赖：OCaml ≥ 4.14、dune ≥ 3.0（Ubuntu：`apt install ocaml ocaml-dune`）。

```bash
dune build
SA_STD_PATH=/path/to/sci ./_build/default/bin/main.exe check prog.sa
SA_STD_PATH=/path/to/sci ./_build/default/bin/main.exe run prog.sa
# ASM：生成自包含汇编，as+ld 直链运行（无 libc 依赖）
SA_STD_PATH=/path/to/sci ./_build/default/bin/main.exe build-asm prog.sa -o prog.s
as -o prog.o prog.s && ld -o prog prog.o && ./prog
# 测试
./_build/default/test/test_sci.exe          # 237 项回归（含 ASM 端到端）
./_build/default/bin/main.exe test prog.sa  # 运行 @test 函数（解释器）
./_build/default/bin/main.exe layout --name Entity --fields "id:u32,pos_x:f64"
./_build/default/bin/main.exe explain 1009  # 陷阱码解释
```

## 覆盖（全量实测）

| 语料 | 结果 |
|---|---|
| `sci/demos/rosetta` 970 例 | **961 原生 exit 0**；8 例拒绝型 demo 正确拦截；1 例服务器 timeout |
| `sci/demos/js` 974 例 | **973 原生 exit 0**；1 例服务器 timeout |
| `sci/demos/support` 65 例 | ok 25、预期陷阱拒绝 30、run_exit 8、no_main 2 |
| `sci/tests` 750 个 .sa | ok 22、no_main 659、check_reject 30、run_exit 37、timeout 1 |
| sa_std extern | ASM 与解释器均 1300/1300 覆盖 |

语料普查口径见 `docs/CORPUS_BASELINE.md`（`tools/corpus_runner.py`）。

## 仓库结构

```
ocaml-sci/
├── dune-project, lib/dune, bin/dune, test/dune
├── lib/          编译器库：sa_types / syntax / trap / capability /
│                 flattener / referee / interp / emit_asm /
│                 layout / compile / sab(桩) / emit_js|llvm|wasm|c(桩)
├── bin/main.ml   `sa` CLI（check/run/build-asm/test/layout/explain…）
├── test/         回归测试（237 项）
├── examples/     hello / fib / vtable（自包含，无 sa_std 依赖）
└── docs/         ARCHITECTURE.md（映射与语义决策）/ MIGRATION.md（台账）
```

## 文档

- `docs/ARCHITECTURE.md` — 模块映射、核心语义对齐点、导入解析规则
- `docs/MIGRATION.md` — Phase 台账、覆盖数字、已知偏差（结算近似等）
- 规格源头：sci 仓 `docs/design.md` / `docs/errorcode.md` / `docs/ebnf.md`，
  sala 仓 `content/03_sa_asm`（模型/语法/流水线/诊断）

## 许可

Apache License 2.0（与 sci 一致）。派生作品须保留原作名 “SA (safe asm,
安全汇编)” 与原作者署名，详见 sci 仓 LICENSE/NOTICE。
