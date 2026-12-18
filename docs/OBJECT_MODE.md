# 对象模式 / 运行时模式（分单元汇编链接）

komodo relay 63146 四点需求的落地。默认整程序模式不变；
`--object` / `--runtime` 是 opt-in 的分单元编译路径，替代
seplink 的剥前奏做法。

## 用法

```sh
# 每个单元一份 .sa，只出本单元函数与只读常量
sa build-asm unit_a.sa --object -o unit_a.s
sa build-asm unit_b.sa --object -o unit_b.s
# 运行时：一份只声明所用 builtin extern 的 .sa
sa build-asm runtime.sa --runtime -o runtime.s

as -o unit_a.o unit_a.s
as -o unit_b.o unit_b.s
as -o runtime.o runtime.s
ld -o prog unit_a.o unit_b.o runtime.o

# 批量并行 + 内容缓存（编译性能，komodo 64049）：
sa build-asm --object --jobs 4 --cache-dir .sa-cache --out-dir units/ unit_*.sa
# --timing 给每单元分段与批量汇总（hits/misses/total）
sa build-asm --timing --object --jobs 4 --cache-dir .sa-cache unit_*.sa
```

缓存键 = 依赖 manifest digest：源文件 + `@import` 闭包 +
`.sai`/`.sal` sidecar（与解析器同一 resolver 解析，依赖变化、
sidecar 新出现、解析结果变化都会换键）+ link/mode/版本/相关
环境（SA_NO_INLINE/SA_PATH/SA_STD_PATH/cwd）。含 `INCLUDE!`/
`INCLUDE_STR!`/`INCLUDE_BYTES!` 的单元仍绕过（宏展开期读文件，
不在闭包内）。命中直接拷贝 `.s`，跳过 parse/verify/emit。

运行时 `.sa` 只写 `@extern` 声明（全程序用到的 builtin 并集），
不要写函数体：运行时模式抑制用户函数与常量，并为每个声明过的
builtin 发射实现。声明了非 builtin extern 也不会生成 exit-99
桩——缺单元在链接期报 undefined symbol，响亮失败。

## 四点对照

1. **`--object` 只出函数和只读常量**：无前奏、无 `_start`、无
   exit-99 桩、无 `.data`/`.bss`。声明过的 extern 留未定义符号。
   `alloc`/`arena_alloc`/释放走未定义的 `sa_heap_alloc` /
   `sa_heap_free` / `sa_oom_die`，由运行时对象提供真符号
   （不响亮拒绝，堆助手成真符号）。
2. **运行时模式出全局符号**：builtin 实现、运行时状态
   （`sa_heap`、chan/sync/task 等表）、`_start` 全部 `.globl`。
   `_start` 调未定义的 `sa_f_main`，由含 `@main` 的单元提供；
   含 main 的单元不必是运行时那份。`.L*` 内部助手仍是运行时
   本地符号。动态链接的运行时加 `--link=dynamic`（dlopen 家族
   照旧）；`--object` 只支持静态，动态直接报错。
3. **调用名与定义名对齐**：调用点是裸名（`call ocaml_alloc`），
   定义标签是 `sa_f_ocaml_alloc`。对象模式下定义单元同时导出
   裸名别名（`.globl ocaml_alloc` + `.set ocaml_alloc,
   sa_f_ocaml_alloc`，同址），调用方与 vtable 槽（写 `sa_f_`）
   都不用改。裸名即导出名：勿与 libc 同名（`main`/`malloc`…）
   除非有意截获。同一单元内 `foo` 与 `sa_f_foo` 并存会别名
   碰撞，发射期直接报错点名。
4. **代码指针校验**：整程序模式保留
   `sa_task_spawn`/`sa_task_spawn_supervised` 的
   `[sa_text_begin, sa_text_end]` 范围校验（字节不变）；运行时
   模式去掉范围校验、保留空指针检查（null 仍返回状态 2），
   入口可位于任一单元对象。`sa_thr_create` 本来就没有文本
   边界校验，分单元加线程不受影响。入口是非空垃圾指针时
   行为未定义（崩溃而非状态 2）——入口是受信代码指针，
   真边界是 `assume_safe` airlock，不是地址范围。

## 注意事项

- 常量标签（`sa_const_*`、文本字面量）是单元本地符号，
  跨单元引用常量请走函数或 vtable，不要直接引用别单元的
  常量名。
- 每个 builtin 只在运行时对象里有一份实现与状态；单元对象
  声明 builtin 只产生未定义引用，不再各带私有副本。
- 整程序模式（无开关）输出与此前逐字节一致。
