# DCE（死代码消除，sci `--dce std|full` 对应物）

2026-12-25 用户令加。实现 `lib/dce.ml`，发射期在
`Emit_asm.emit_asm` 内裁剪，`bin/main.ml` 提供 CLI。

## 用法

```sh
sa build-asm prog.sa --dce std    # 只裁不可达的 sa_std 函数体
sa build-asm prog.sa --dce full   # 裁所有不可达函数 + 只被它们引用的常量
sa build-asm prog.sa --dce off    # 全发（历史输出）
SA_DCE=full sa build-asm prog.sa  # 环境变量同义
SA_DCE_STATS=1 sa build-asm prog.sa --dce full   # stderr 报 live/dead 数
```

默认：整程序（whole）模式 `std`（与原版 sci 默认一致）；
`--object` / `--runtime` 模式 `off` 且显式 `--dce` 也不裁
（见下）。`--dce` 进批量缓存键 flags，`SA_DCE` 进 SA_* 环境键，
切换档位不会吃到旧缓存产物。裁剪发生时输出带一行注释
`# dce mode=... dead_funcs=N dead_consts=M`；无可裁时输出与
`off` 逐字节一致。

## 语义

- 根：`main`、带体 `@export`、`@ffi_wrapper`、`@test`、`@gpu`。
- 边：直接 call、活常量的 vtable 槽，以及保守网——活函数
  源码行 / 活常量字节里出现任一已定义函数名（token 级，
  含 `sa_f_<name>` 拼写）即保留该函数，覆盖回调地址被取、
  按名分发、Native 原文引用等未建模形态。宁可多留，不误删。
- `std`：只有函数体来源在 `sa_std/` 目录下（flatten 后
  entry 指令的 origin_file）且不可达才裁；用户代码全保留，
  常量不裁（常量无来源文件记录）。
- `full`：所有不可达函数都裁；只被死函数引用的常量
  （含死 vtable）一并裁。**只适用于真整程序**：入口就是
  main/export 的独立程序。库式单元（函数等别的单元来调）
  用 full 会把对外函数裁掉——那正是 std 档存在的理由。
- `--object` 不裁：每个定义都是全局 `sa_f_<name>` 符号，
  跨单元调用方以无冒号 `@export` 声明、定义侧仍是普通
  `@name`，单单元可达性证明不了死。那条流水线的 DCE 是
  链接期 `SA_FUNCTION_SECTIONS=1` + `ld --gc-sections`
  （density 配方已含）。后端 DCE 的收益在整程序模式的
  体积与编译时间（死函数不发射）。

## 实测（2026-12-25，sla-native 代表单元，whole 模式）

| 单元 | off .text | full .text | 变化 | dead 函数 |
|---|---:|---:|---:|---:|
| provider_env | 373,881 | 356,931 | −4.5% | 8 |
| config_model | 1,352,369 | 680,855 | −49.6% | 56 |
| tool_updates | 2,811,131 | 2,131,061 | −24.2% | 50 |
| live_overlay | 2,364,598 | 2,182,147 | −7.7% | 23 |
| npm_config | 1,352,786 | 669,836 | −50.5% | 53 |
| pooled | 8,254,765 | 6,020,830 | −27.1% | — |

config_model 编译墙钟中位 1.08s → 0.84s（交错三轮，
死函数不发射）。注意这些单元的 main 多为桩、函数本为
跨单元库面，full 数字证明的是「整程序口径下死代码占比」，
不是 ococ 整栈可直接兑现的体积——整栈走 object +
gc-sections，那部分死代码链接期已裁。std 档在单文件
生成语料上无 std 来源、等于 off；sa_std import 形态的
整程序才兑现 std 裁剪（探针已验）。
