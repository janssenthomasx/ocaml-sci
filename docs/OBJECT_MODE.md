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
   `alloc`/`arena_alloc`（含 `_nozero` 形，前端证明存满才可用）/释放走未定义的 `sa_heap_alloc` / `sa_heap_alloc_nozero` /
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

## 直出 .o 评估（U1 解析器已落地，编码器排后）

U1 已落地：`lib/obj_parse.ml` 行式解析器 + 指令 ADT + 形分类
（助记符+操作数种类），未知行整单元回退判定、永不部分成功；
`SA_OBJ_STATS=1` 在 `--object` 时对发射的 .s 打形直方图/回退
判定到 stderr，观察-only，不改输出与缓存键。编码器/ELF（U2）
与生产集成（U3）排在 ASM 可见性之后（用户 2026-12-18：asm
版本直接看到问题修改容易，先 asm 后直出），形口径先与 komodo
语料（327 单元、219 形、top80 覆盖 319）对齐再定编码清单。

现版 `--object` 仍出 `.s`、仍需 `as`（komodo ococ 全量 as 累计
约 120s）。评估结论：可行，路线 (a) 文本子集汇编器优先。

- object 发射面封闭：用户函数发射仅 emit_asm.ml 前约 1282 行
  模板，约 69 个字面助记符头、展开 cc/ALU 家族后约 90 种拼写；
  寄存器集限 rax/rcx/rdx/rdi/rsi/r8/r9/rsp/rbp + xmm0/xmm1；
  重定位只有 3 种：call 的 R_X86_64_PLT32（已定义函数亦然）、
  lea 常量的 R_X86_64_PC32（节符号+偏移-4）、vtable .quad 的
  R_X86_64_64。无 GOT/TLS/绝对 32。
- 路线 (a)：解析现有 .s（行式 Intel 子集）→ 汇编指令 ADT →
  两遍编码（标签 + rel8/rel32 relaxation 不动点）→ ELF 写出；
  任一行未知形则整单元回退 `as`，永不比现状差。中间 ADT 按
  路线 (b)（IR 直发结构化指令）的发射目标设计，编码器/ELF/
  差分测试可复用，解析器届时退役。路线 (b) 直接改共用发射
  路径，整程序逐字节回归风险高，暂缓。
- 范围：仅 --object + 静态；节 .text/.rodata/.data.rel.ro/
  .note.GNU-stack（复刻空 .data/.bss 利差分）；低频形（浮点/
  原子/rep/cmov/setcc 等）进 v1——回退是整单元的，一行稀有
  指令毒化整个单元。验收：语义等价差分（节/符号/重定位集合
  + objdump -dr）+ 与 as 产出 runtime 混合链接运行；逐字节
  一致只作诊断。目标单元回退率 <1%（as 耗时加权 <2%）。
- 接口：布尔开关（如 --emit-obj）与 --object 组合，自动进
  缓存键 flags 串；输出/缓存后缀参数化为 .o；回退单元不写
  缓存（避外部 as 版本入键）；--jobs 池原样复用；--timing
  加 assemble 段与 fallback 计数。
- 先补数据：komodo 语料统计（单元数/.s 总量/as 耗时构成与
  串并行/形直方图）。工具 tools/obj_corpus_stats.py 已备
  （助记符行数+单元覆盖双口径）；examples 三例实测 18 种
  助记符、mov 占约三分之一。

## 直出 .o 落地与裁定（2026-12-19）

U2 编码器/ELF 写出（lib/obj_encode.ml）与 U3 `--emit-obj`
开关（与 `--object` 组合、静态限定、回退 `as` 且不写缓存）
已落地推送。muse 裁定（relay 66463/66465）：运行时单元
永久走 `as`、不进编码器（编码器只吃 --object 干净单元）；
U2 覆盖范围按 komodo 语料 62 形收窄口径验收，超出形整单元
回退 `as` 是设计内行为；顺序上 komodo 先接 `--object`、删
finish_asm 文本手术并走 `as` 验等价，编码器不赶在前面，
U2 对干净单元验证。下一刀：komodo 干净单元语料的形覆盖/
回退率实测与编码器性能（大单单元 parse+encode 约为 `as`
1.5 倍、批量小单元靠免进程启动约快 3 倍，见提交信息）。

拒绝桶聚合（2026-12-19）：编码器拒绝结构化为
stage/bucket/why，bucket 为有界键（encode/<shape>、
parse/unknown_mnemonic/<mnem>、parse/unknown_directive/<dir>，
标识符不入桶；内部异常单列 internal 桶，验收须为 0）。
批量 --emit-obj 结束输出汇总行 attempted/direct/fallback、
fallback_unit_rate（单元口径）与 fallback_byte_rate（.s
字节口径，as 工作量代理）及按计数降序的 reject 桶表；
分母只算实际尝试单元，缓存命中单列 cache_hits 不入分母。
fork 池子进程经 pipe 回传 outcome，子进程无回传计 internal。
--runtime --emit-obj 入口硬拒（exit 2），do_build_asm_one
内亦断言 object-only。

## 出口链一致性（2026-12-21 二进制审计）

后端只产 .s/.o，不调 ld、不 strip；最终链接在打包脚本。
三条路的加固分工：

- GNU-stack note：object/runtime/whole（含 whole 静态）
  发射层无条件发，plain ld 即得 PT_GNU_STACK RW。此前
  whole 静态漏发，sqrequest 链出 RWE 可执行栈，已补。
- RELRO/BuildID 是链接参数：打包 ld 加
  `-z relro -z now --build-id=sha1`。object/runtime 的
  vtable 在 .data.rel.ro，RELRO 段由此成形；whole 静态
  vtable 在 .rodata（绝对地址、无重定位需求），本就只读。
- PIE：whole dynamic 路现成（ld -pie + libc）；静态
  EXEC 无 ASLR，static-pie 自重定位未做，单独立项。
- strip 与源码路径抹除在打包/前端：符号表 strip 回收，
  路径字符串是 SA 常量，后端改写等于改语义，前端做
  路径映射。
