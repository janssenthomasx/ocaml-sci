# ocaml-sci 架构

本文记录 ocaml-sci 的设计依据与模块映射。规格来源优先级（与 sci 仓一致）：

1. `sci/src/common/{instruction,signature,capability,trap,atomic}.zig`（代码现状）
2. `sci/docs/{errorcode,ebnf,design}.md`、`sci/docs/llm_cheat_sheet.md`
3. sala 帮助文档（`sala/content/03_sa_asm` 概念模型/语法/SAB/流水线/诊断、
   `04_cli` 命令面、`06_stdlib` 契约形态）

sala 是双语 CHM 风格帮助站（25 章，中英文一一对应）；它描述的语义与
sci 源码基本一致，但数值表（枚举、错误码、命令清单、stdlib 规模）是
带日期快照，落后于现行 sci 源码。本工程直接以源码为准的点：

- InstKind 实为 **44 种**（sala 白皮书称 40；`transfer/memcpy/memset/memmove`
  末位追加，SAB 原始字节序 append-only）。
- Trap 共 **63 种**，公开数值码 1001–1063 由显式表给出（与枚举序无关）。
- CLI 一级命令 30 个（`sci/src/cli/types.zig`），本工程只实现 ASM 相关子集。

## 流水线（与 sci 的 Y 形双输入同构）

```
.sa 文本 ──► Flattener ──────────────┐
                                     ├─► 扁平 IR ─► Referee ─► (已验证模块)
.sab 二进制 ─► SAB Decoder ──────────┘                    ├─► ASM 发码（当前唯一产品后端）
（Phase 3 暂缓）                                          ├─► 解释器（sa run / sa test 预言机）
                                                           └─► JS/LLVM/WASM/C（deferred 桩）
```

扁平 IR 是两路的汇合点；Referee 是纯函数；解释器与发码器不感知输入来源。

## 模块映射（sci Zig → ocaml-sci OCaml）

| sci 侧 | ocaml-sci | 说明 |
|---|---|---|
| `src/common/signature.zig` | `lib/sa_types.ml` | PrimType 15 / CapPrefix 4 / FunctionKind 6 / Atomic*——变体顺序即 SAB tag，禁止重排 |
| `src/common/instruction.zig` | `lib/syntax.ml` | 44 InstKind / 56 OpKind；OCaml 用带类型变体替代四槽操作数数组，SAB 层单点翻译 |
| `src/common/capability.zig` | `lib/capability.ml` | u16 掩码 12 位 + 20 行真值表数据驱动 |
| `src/common/trap.zig` | `lib/trap.ml` | 63 陷阱名/码/解释文本 + TrapReport JSON |
| `src/flattener/`（行分类/#def/宏/导入） | `lib/flattener.ml` | 导入展开（含 .sai/.sal 侧车）、禁用语法扫描、[MACRO]/EXPAND/[REP]/[IF]、#def 求值与折叠、@target 物化（native）、逐行分类 |
| `src/referee/` + `src/verifier/`(~29k 行) | `lib/referee.ml` | 基本块数据流：入边掩码合并（Phi）+ 线性转移；ephemeral 标量、借用升级、气闸舱、transfer、原子序、fn-size 守卫(sci 口径：2000 警告/5000 报错，不可取消，--fn-size-warn/--fn-size-error 可调阈值)、调用形状预检 |
| `src/interp/` | `lib/interp.ml` | (block,offset) 内存 + overlay 值槽；别名算子按 lhs 跟踪类型分派；sa_fmt/sa_math/memcpy 家族/pthread(同步)/npm/handle 罐头内置 |
| `src/emit_x86/`（asm 后端）+ `src/cli/build_asm_link.zig` | `lib/emit_asm.ml` | 当前唯一产品后端：Intel 语法自包含汇编，栈槽寄存器模型、256MiB 堆（SA_HEAP_BYTES 单点定义，size-class 核心分配器 + raw bump）、fallible 约定 eax=status/rdx=value |
| `src/emit_js|emit_llvm_llvmc|emit_wasm|emit_c/` | `lib/emit_js.ml` 等桩 | deferred，响亮报错（ASM-only 方向） |
| `src/sab/` | `lib/sab.ml` | deferred（Phase 3）；格式规格已确认：容器/池/签名段/常量段与 sci 字节兼容，空模块黄金向量 19 字节 |
| `src/cli/`（30 命令） | `bin/main.ml` | 实现 check/run/build-asm/build-js(桩)/build-ll(桩)/build-wasm(桩)/build-c(桩)/test/layout/explain/sab-disasm(桩) |
| `src/layout.zig` | `lib/layout.ml` | `sa layout` 对齐计算 §3.6b |

## 核心语义决策（与 sci 对齐处）

- **五符号契约** `= & ^ ! *` + `?`：CapabilityMask u16 位机
  （Active 0x01 / Locked_Read 0x02 / Locked_Mut 0x04 / Consumed 0x08 /
  BorrowView 0x10 / FfiBorrow 0x20 / Untracked 0x40 / Fallible 0x80 /
  Immutable 0x0100 / InteriorPtr 0x0200 / OwnsChildren 0x0400）。
- **借用方向由后续 store 推导**：`&r` 先是共享视图，经视图的 store
  将父寄存器升级 Locked_Mut（R5.9）；`&mut r` 为显式独占（分类器接受）。
- **ephemeral 标量**：op 结果、标量 load、标量按值参数、短暂量等
  无所有权义务——可重绑、可在 return 前不释放（sci 的
  EphemeralScalar 标志在 verifier 中的豁免语义）。
- **Phi 合并**：与 sci 的 AND 语义等价实现为数据流 join——Uninitialized
  与任意状态兼容（取定义侧）、借用视图独占升级取 AND、其余不一致
  报 PhiStateConflict；Active vs Consumed 必冲突（phi_conflict 夹具）。
- **fallthrough**：落入标签合法（顺序执行）；非法的是终结指令后直接
  跟非标签指令、以及函数体末尾无终结符（对齐 verify_body.zig）。
- **EarlyReturnLeak**：只查 fallible 函数内、从未在函数内任何位置
  释放过的堆根寄存器（`?` 的失败边会真正泄漏的那些）。
- **所有权结算近似**：sci 的 effects/ledger 证据系统（store 转交、
  按值传参转交、循环投影）在本工程用近似规则实现——store/按值
  传递后寄存器转 Untracked、循环内 alloc 豁免出口泄漏与重绑。
  这些近似以 demos 全绿为验收，对个别诊断精度有已知偏差（见
  MIGRATION.md「已知偏差」）。
- **别名算子**（div/rem/gt/lt/shr）：按 lhs 跟踪类型决定符号性
  （sci 解释器 `kind` 分派同理），非别名算子按名义符号性。
- **截断语义**：trunc/bitcast 到有符号目标须符号扩展（396 号例）；
  lshr 按 lhs 宽度先掩码再逻辑右移（347 号例）。

## 导入解析（对齐 sci pkg/resolver）

相对导入先试 `base_dir/import_path`，不存在则逐段剥离首段重试
（`resolveRelativeImport` 回退循环）。这一条同时解释了三类 demo 的
预期行为：`src/helpers/index.sa` 自 `src/index.sa` 可达（剥离 `src/`）、
`consumer/../layout/slot.sal` 自 `consumer/` 可达（OS 解析 `..`）、
502 号 demo 的裸跨目录导入被拒（剥离后仍无此文件）。无扩展名路径
按 `.sa → .sal → .sai` 探测。`sa_std/` 前缀走 SA_STD_PATH 搜索。
每个 `.sa` 文件自动注入同茎 `.sai`/`.sal` 侧车（seen 集去重）。

## 构建与运行

```bash
dune build
dune exec -- sa check prog.sa
dune exec -- sa run prog.sa
dune exec -- sa build-asm prog.sa -o prog.s
as -o prog.o prog.s && ld -o prog prog.o && ./prog
./_build/default/test/test_sci.exe   # 89 项基础语法回归
```

## ASM 链接模式（U0/U1，2026-12-17 用户批准 A 路线）

- 默认 `--link=static`：历史 syscall-only 输出，字节不变，
  `as + ld` 静态链接，无 libc。
- opt-in `--link=dynamic`：入口经 `__libc_start_main`，仅
  DT_NEEDED libc.so.6；quic/ts/keyring 等可选库运行时 dlopen，
  缺库保持 probe/caps/apt 提示语义，不在 ld.so 阶段失败。
  链接：`as -o prog.o prog.s && ld -pie --dynamic-linker
  /lib64/ld-linux-x86-64.so.2 -o prog prog.o -lc`。
- dynamic 卫生：vtable/time/regex 指针表入 `.data.rel.ro`
  （无 TEXTREL）、`.note.GNU-stack`、`__dso_handle`、奇数栈参
  调用对齐垫、stack_alloc 最小 16；libc 同名本地桩
  （dlopen/dlsym/malloc/free/realloc/mem*/strlen/mmap/munmap/
  mprotect/signal）在 dynamic 下抑制，改走 libc PLT，避免截获。
