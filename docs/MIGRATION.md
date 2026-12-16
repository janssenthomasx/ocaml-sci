# ocaml-sci 迁移台账

方向（2026-12 确认）：**只做 ASM 平台**（x86-64 GNU as 输出），
**先基础语法、后 sa_std 推广**。其他平台后端冻结为响亮报错桩。

## 覆盖现状（最终全量实测）

| 语料 | 口径 | 结果 |
|---|---|---|
| `sci/demos/rosetta` 970 例 | check → build-asm → as → ld → 原生运行 | **958 exit 0**；8 例为 sci 预期的拒绝型 demo（205×3/226 循环导入拒绝、207 多版本冲突、227 影子定义拒绝、243 契约签名不匹配、502 裸跨目录导入拒绝——均正确拦截）；4 例缺运行时（301/302 HTTP、963/964 gzip 压缩） |
| `sci/demos/js` 974 例 | 同上 | **962 exit 0**；12 例缺运行时 extern（task_spawn/http/compress 等） |
| `sci/tests` 750 个 .sa | check + `sa test`（解释器）+ build-asm/as | 见测试普查（保存在仓库外调查脚本输出）；@test 语义以解释器为预言机 |
| `sci/demos/support` 65 例 | check 陷阱名核对 | 预期陷阱夹具全部命中对应 Trap；探针类（*_probe/macro_*）全部通过 |
| ocaml-sci 自带单测 | `test/test_sci.ml` | 89 项（类型/陷阱表/真值表、Parser 形式、Referee 陷阱、解释器语义、layout、SAB deferred、ASM 端到端） |

## Phase 1：基础语法与语义（已完成）

- Flattener：导入展开（相对路径逐段剥离回退 + 扩展名探测 + .sai/.sal
  侧车注入）、禁用语法扫描、#def（含宏内 #def、表达式求值、重复定义
  规则）、[MACRO]/EXPAND/[REP]/[IF]（卫生重命名 + %param 构造导出名
  豁免、深度上限 256、UndefinedMacro）、@target native 物化、
  @const 全形（utf8/hex 转义/vtable/struct）。
- 行分类全形式：alloc/stack_alloc/load/take/store/ptr_add/op(含别名)/
  call/call_indirect(携带签名)/jmp/br/br_null/return/ret/panic/
  panic_msg/transfer/memcpy/memset/memmove/原子族/assume_*/raw_cast/
  borrow(&mut)/move/release/assign/? 与裸 ?/va_*/native($…$) 均已解析。
- Referee：63 Trap 全表、Phi 合并、ephemeral 标量、借用升级、
  气闸舱、fallible 与 EarlyReturnLeak、常量不可变、栈逃逸、
  InteriorPtr 与 alloc 根规则、原子序（cmpxchg 组合在 Flattener、
  同址 RMW 在 Referee）、fn-size 守卫（10000）、调用形状预检、
  @test 出口泄漏豁免（对齐 sci check_exit_leaks 测试路径）、
  @sys_* 内在函数免声明。
- 解释器：全部核心指令语义（含别名算子按跟踪类型分派、截断符号
  扩展、lshr 宽度掩码、f32 舍入、指针加法、fallible 解包）。

## Phase 2：ASM 后端与运行时（进行中）

已完成：
- x86-64 Intel 语法发码：全核心指令（atomics 降级为单线程序、
  memcpy/memmove/memset、fallible 约定、call_indirect、vtable 数据段）。
- 自包含运行时内置：sa_print_bytes/sys_*、sa_fmt_*（i64/u64/bool/bytes
  + buffer 三元组 + into 变体；**f64 格式化未实现**，桩 exit 99）、
  堆分配（尺寸头 bump + sa_mem_free/realloc）、libc memcpy/memset/
  memmove/memcmp/strlen、malloc/free/realloc、mmap/munmap/mprotect
  （含 demo 型 2 参 mmap 的静态兼容页形式）、sa_math_floor/ceil/sqrt/
  sin/cos/pow（x87）/random、pthread_spawn/join（clone 线程）、
  罐头兼容 extern（fd_open/read/close、signal、sqlite3_*、dlopen/
  dlsym/dlclose——按 sci 兼容运行时返回值）、npm 家族
  （totalmem/parallelism/isabs/iseq）、handle 家族
  （ee_new/on/emit、make_callback/poll 队列、os_user_info/ui_username、
  hash_new/update/digest/buf_length、sa_js_value_release）。

未完成（按优先级）：
1. sa_http_client/server 表面（301/302）：需要套接字运行时 +
   外部 echo 服务器夹具；解释器侧可用 Unix socket 实现，ASM 侧
   为 syscall 级 HTTP，均未做。
2. gzip 压缩 extern（963/964 的 sa_std_compress_*）：未实现。
3. sa_fmt_f64 / sa_fmt_f64_into（ASM）：未实现（解释器已实现）。
4. task_spawn/join（demos/js 的 sa_task_*）：未实现，12 例 exit99
   的主要来源之一；语义为协作式任务队列，可在解释器与 ASM 各做
   简化实现（spawn 入队、join 从队列头取回调执行）。

## Phase 3：SAB（暂缓，规格已确认）

`lib/sab.ml` 为响亮报错桩。格式规格（已对 sci 源码逐字节确认）：
容器 `SAB\0` + v4.0 + ULEB 段数恒 4；段 1 符号池（ULEB 计数+长度前缀串）、
段 2 函数签名（字段序见 writeFunctionSigs）、段 3 常量声明
（ConstValue 标签 hex0/utf8 1/repeat 2/struct 3/vtable 4）、
段 4 指令（kind 1B + ULEB 行号 + 可选 op_kind + 恒 4 操作数
（15 标签：0 none/1 reg/2 symbol/3 label/4 func/5 imm_i64/6 imm_u64/
7 imm_int/8 imm_float/9 op_code/10 cap_prefix/11 offset/12 ty/
13 text/14 native_text）+ 原子元数据 + upstream_loc）。
空模块黄金向量 19 字节：`53 41 42 00 04 00 04 01 01 00 02 01 00 03 01 00 04 01 00`。
本工程 IR 用带类型变体，SAB 层做单点翻译；指令布局为文档化自有
布局（docs/SAB_LAYOUT.md 待补，Phase 3 时与 sci 逐 kind 核对操作数槽位）。

## Phase 4：其他平台（冻结）

JS/LLVM/WASM/C 后端按 ASM-only 方向冻结：CLI 命令保留但响亮报错，
代码为桩（Emit_asm 以外的三后端模块仅含类型签名）。
恢复条件：ASM 覆盖稳定且 sa_std 推广完成后另行立项。

## 已知偏差（与 sci 的语义近似点）

- 所有权结算：sci 的 effects/ownership-ledger 证据系统（store 转交、
  synth 参数转交、循环投影、私有化 prov 分析）不可完全复刻；
  本工程用「store/按值传递后转 Untracked、循环内 alloc 豁免」近似。
  影响：个别本应拦截的泄漏/双重释放会被放行（以 demos 全绿为先）。
- femtolisp 宏卫生：sci 的宏卫生重命名规则本工程以
  「%param 构造名/参数值豁免」近似；标签必须列首的 sci 约束
  本工程放宽（缩进标签也可定义）。
- 原生逃逸 `$...$`：ASM 后端输出为注释丢弃（LLVM 风格 asm 语法
  与 GNU as 不互通）；解释器 panic(102)。117 号 demo 的空 asm
  因此可运行，非空 native 将静默不一致（已在发码处注释标明）。
- 解释器内存越界：按 sci 宿主指针行为扩容块而非 panic(101)
  （176 号 demo 的布局越界写靠此通过）；空指针/负偏移仍 panic。
- f64 格式化（sa_fmt_f64）：解释器已实现，ASM 未实现。
- http/compress/task 运行时 extern 未实现（exit 99 桩）。
- `sci/tests/include_macro_unit.sa` fixture 本身不把 INCLUDE_STR! 的常量
  存入 text_slice（与 sci 宏实现一致，疑似上游坏 fixture；被 cli_smoke
  引用的 expand_unit 变体可正常工作）。
- `sci/tests/build_threshold_013` 生成夹具的运行时约定（TS 转译柄布局）
  非基础语法范围；k13_returns_ptr 是解引用整数常量的非法程序
  （ASM 段错误、解释器干净报错，与源语义一致）。
