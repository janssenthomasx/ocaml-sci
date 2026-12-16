# ocaml-sci 工作约定

本工程是 sci（SA 编译器，Zig 实现）的 OCaml 重构。方向已定（2026-12）：
**只做 x86-64 ASM 目标平台，其他平台（JS/LLVM/WASM/C）暂不处理；
先保证基础语法与语义正确，再推广到 sa_std 全面覆盖。**

## 编码约定

- 中文文本文件（Markdown/TOML/JSON）读写必须显式 UTF-8：读用
  `Get-Content -Encoding UTF8`（Windows）或 `read_file` 工具；写用
  `Set-Content -Encoding UTF8` 或补丁工具，禁止未指定编码的写入。
- 终端输出乱码时先按 UTF-8 重读确认，不要直接认定文件损坏。

## 工具链

```bash
# 依赖: OCaml 4.14.x, dune >= 3.0
# 当前工具链: opam switch 4.14.2 (系统 apt 4.14.1 亦可, 源码兼容)
eval $(opam env --switch=4.14.2)
dune build            # 库 + sa 可执行文件 + 测试
dune exec -- sa --help
# 单元测试（89 项，含 ASM 端到端 spot check，需 as/ld 在 PATH）
./_build/default/test/test_sci.exe
# demos 覆盖（以 sci 仓的 demos 为语料；sa_std 搜索路径）
SA_STD_PATH=/path/to/sci ./_build/default/bin/main.exe check prog.sa
SA_STD_PATH=/path/to/sci ./_build/default/bin/main.exe build-asm prog.sa -o prog.s
as -o prog.o prog.s && ld -o prog prog.o && ./prog
```

## 施工顺序（当前阶段）

1. **基础语法与语义**（Flattener 行分类全形式、Referee 陷阱语义、
   解释器数值语义）——以 `sci/demos/support/*.sa` 预期陷阱集和
   `test/test_sci.ml` 为回归基线。
2. **ASM 后端对 demos 的覆盖**（rosetta + js 两套 demos 全量）。
3. **推广到 sa_std**：宏促进库（PRINT!/FORMAT!/INCLUDE_STR! 等内建宏）、
   运行时 extern（http/socket/SQLite 等按需）。

不在当前范围：SAB 二进制互通（`docs/MIGRATION.md` Phase 3）、
JS/LLVM/WASM/C 后端发码、包管理子系统。相关 CLI 子命令保留，
但响亮报错（deferred），不做静默回退。
