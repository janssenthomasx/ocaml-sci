# 小堆压力定位：SA 后端阻塞（2026-12-29）

## 结论与限制

不是dyn环境引用计数修复引入的问题。17条指令、无SLA/dyn/capture的SA也复现。
不动SA编译器的用户约束仍有效，未修改`emit_asm.ml`、`obj_encode.ml`或其他后端文件。
本报告是定位及移交，不是已修复声明；禁止以扩大堆、关闭测试或静默换后端冒充修复。

## 原生证据

- SLA探针4MiB堆、捕获`[i32;1024]`：循环1/32/128/256/512均exit42，1024超时。
- GDB原生中断：卡在`.Lsa_hf_lock_try`，`sa_heap_lock=1`、`sa_heap_mt=0`。
- direct `.o`反汇编读取`sa_heap_mt+1`，不是实际符号地址。例如最小SA ELF：
  `401629: cmpq $0x0, ... # 405039 <sa_heap_mt+0x1>`。
  `nm`为`sa_heap_lock=0x405030`、`sa_heap_mt=0x405038`。
  偏移读取跨入freelist低字节，复用后误认为多线程，堆锁循环不返回。
- 同一份SA经GNU as/ld后消除这个锁循环，但仍exit235：
  `fatal: out of memory: SA heap arena exhausted (SA_HEAP_MB build size); allocation failed`
  `heap cursor/free/desc_free/req/core_live/desc_live: 4194288 4171456 0 16 18446744073709527392 0`
  空闲字节约4MiB但16字节分配失败，core_live无符号下溢；运行时复用仍有独立缺陷。
- epoch77和epoch78编译最小SA的对象完全相同，SHA256：
  `5350b17bac9e0d73d00166f047ae2ae5227fdc10505a7eef9ad92c201370b6e8`。
  字节一致仅用于隔离前端改动；实际失败也分别原生执行确认。

## 可复现命令

```bash
python3 tools/slafix_heap_probe.py
```

脚本只读调用现有编译器，固定SA_HEAP_MB=4，在临时目录编译、GNU as/ld链接、限时原生执行；
默认direct超时、gnu-as exit235，脚本exit1。不加入passing回归或GHA全绿门，以免掩盖受禁改限制的已知失败。
输入`test/slafix/sa_heap_pressure_probe.sa`：`check`为`OK (17 instructions, gas 17)`。
小块-only（两个alloc16、131072次）同样原生超时，缺陷不依赖数组或4104的分配形状。

## 后续修复归属

1. SA负责方修direct对象的RIP-relative立即数指令位移（含尾随立即数字节）的编码；全面复核读/写符号偏移。
2. 独立修运行时复用/计数：GNU as路径仍失败，不能只修direct位移就关闭本问题。
3. 此后重跑本probe及SLA小堆压力，要求两种原生路径exit42，并验证正常dyn所有权回归32/0。

截至记录：`84f6dd5` GHA52447891743仍in_progress、apt步骤未结束；
`5721258` GHA52450438672 pending。未取消旧run、未假设全量成功。
