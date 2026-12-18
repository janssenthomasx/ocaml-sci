# sa_std_tui — 内置 TUI 核心（ocaml-sci 扩展）

用户令（2026-12-17，经 muse relay 58575）：ocaml-sci 默认增加 TUI
支持，`sa_std` 内置 TUI 核心默认可用、链接按需。sci 的 sa_std 没有
tui extern（只有 `sa_term_*` 原始模式/epoll），本族是 ocaml-sci
扩展 ABI，interp 与 ASM 双路同语义、渲染字节流逐字节一致。1300
计数仍是 sci sa_std 对照口径，本族不并入。

链接按需：ASM 侧仅当程序声明 `sa_std_tui_*` 时才发射对应函数体与
槽位 BSS；只声明 `sa_std_tui_supported` 不拉入核心。

## Extern 清单

```sa
@extern sa_std_tui_supported(&out_flags: ptr) -> i32
@extern sa_std_tui_create(cols: u64, rows: u64, &out: ptr) -> i32
@extern sa_std_tui_destroy(h: u64) -> i32
@extern sa_std_tui_enter(h: u64) -> i32
@extern sa_std_tui_leave(h: u64) -> i32
@extern sa_std_tui_resize(h: u64, cols: u64, rows: u64) -> i32
@extern sa_std_tui_size(h: u64, &cols: ptr, &rows: ptr) -> i32
@extern sa_std_tui_clear(h: u64) -> i32
@extern sa_std_tui_invalidate(h: u64) -> i32
@extern sa_std_tui_set_cell(h: u64, x: u64, y: u64, cp: u32, fg: u32, bg: u32, attrs: u32) -> i32
@extern sa_std_tui_write_text(h: u64, x: u64, y: u64, &text: ptr, len: u64, fg: u32, bg: u32, attrs: u32, &out_written: ptr) -> i32
@extern sa_std_tui_render(h: u64, &out: ptr, cap: u64, &out_len: ptr) -> i32
@extern sa_std_tui_flush(h: u64) -> i32
@extern sa_std_tui_feed(h: u64, &bytes: ptr, len: u64) -> i32
@extern sa_std_tui_poll_event(h: u64, timeout_ms: i32, &out_event: ptr) -> i32
@extern sa_std_tui_set_cursor(h: u64, x: u64, y: u64, visible: u64) -> i32
```

状态码（sa_term 口径）：0 成功，1 参数无效，2 坏句柄，3 越界，
5 容量满，6 IO 错误，8 stdin 不是 tty，9 输出缓冲不足
（`out_len` 仍写所需长度，diff 不提交，可加大缓冲重试）。

## 探针

`supported` 写 u32 位标志：1 raw mode + alt screen，2 鼠标
（SGR 1006），4 真彩，8 单元格 diff 渲染，16 bracketed paste，
32 resize 事件，128 光标定位。双路均返回 191（64 宽字符预留）。

## 会话与单元格

- `create(cols, rows)`：1..512 列、1..256 行，最多 16 个活会话；
  句柄不透明 u64，`destroy` 后复用/重复 destroy 返回 2。
- 单元格：码点（0 归一为空格；代理区/超 U+10FFFF 返回 1）、
  fg/bg 为 `0x00RRGGBB`，`0xFFFFFFFF` 表示终端默认色；
  attrs 位：1 粗体、2 暗淡、4 斜体、8 下划线、16 闪烁、
  32 反显、64 删除线。
- `write_text` 按 UTF-8 解码逐格写入，`\n` 回到起始列下一行，
  `\r` 回起始列，控制字符跳过，写到右边缘停；`out_written`
  为实际写入格数。宽字符（CJK 等）按一格计，调用方自行排版。
- `resize` 保留重叠区域并强制全量重绘；`clear` 全格重置为
  默认空格；`invalidate` 强制下一帧全量重绘。

## 渲染（diff）

`render` 只输出与上一帧不同的单元格（行优先），带 run 合并：
与上一输出格相邻（非行尾）时省略 `ESC[y+1;x+1H` 定位，样式
（fg/bg/attrs）未变时省略 `ESC[0[;attrs][;38;2;r;g;b][;48;2;r;g;b]m`，
其后是 UTF-8 码点；有输出时末尾追加 `ESC[0m`。无变化时长度为 0。
全屏真彩帧输出约从 48B/格降到约 1B/格。
`flush` 等价于 render 后整段写 stdout（未 enter 也可 flush）。
`set_cursor(h,x,y,visible)`（越界返回 3）后，每帧 render 末尾追加
`ESC[y+1;x+1H` + 显示/隐藏光标序列（无 diff 时亦输出该尾巴）；
未调用时渲染字节与旧版一致。

## enter / leave

`enter`：保存 stdin termios 并切 raw（关 ICANON/ECHO/ISIG/ICRNL/
IXON/OPOST，VMIN=1），向 stdout 写 alt screen + 鼠标 1000/1006 +
bracketed paste 2004 + 隐藏光标 + 清屏，并强制全量重绘；stdin 非 tty 返回 8 且不输出。
重复 enter 幂等返回 0。`leave` 写恢复序列（显示光标、关 paste、关鼠标、
退 alt screen）并恢复 termios；未 enter 时幂等返回 0。
`destroy` 会先 leave。

## 事件

`poll_event` 先消费已排队字节（`feed` 注入或此前读入的残留），
否则按 `timeout_ms`（-1 阻塞）poll stdin。事件结构体 32 字节，
8 个 u32：`kind, code, x, y, mods, button, 0, 0`。

- kind 0：超时无事件；1：按键；2：鼠标；3：resize（x=新列数、
  y=新行数）；4：stdin EOF；
  5：bracketed paste 开始（ESC[200~）；6：paste 结束（ESC[201~），
  之间的内容仍按普通按键事件逐个报告。
- 按键 code：可打印/控制键为码点（Tab 9、Enter 13、Esc 27、
  Backspace 127）；特殊键 Up 1001、Down 1002、Right 1003、
  Left 1004、Home 1005、End 1006、PgUp 1007、PgDn 1008、
  Insert 1009、Delete 1010、F1..F12 1011..1022、Backtab 1023。
  支持 CSI（`ESC[A`、`ESC[1;5A`、`ESC[3~`、`ESC[Z`）与 SS3
  （`ESC OP` 等）及 Alt+键。
- mods 位：1 Shift、2 Alt、4 Ctrl（Ctrl+字母以控制码点 +
  mods=4 报告）。
- 鼠标（SGR 1006 `ESC[<b;x;yM/m`）：code 1 按下、0 释放、
  2 拖动；button 0 左、1 中、2 右、64 滚轮上、65 滚轮下；
  x/y 为 0 基坐标；mods 同上。
- resize 来源：`enter` 后装 SIGWINCH watch（覆盖原处置，`leave`
  恢复默认），`poll_event` 在排队按键之后、等待之前检查，尺寸取
  TIOCGWINSZ（stdin 优先、stdout 次之、会话尺寸兜底），钳制到
  512x256；事件不自动改会话尺寸，调用方收到后调 `resize(x, y)`。
  xterm 窗口尺寸报告 `ESC[8;rows;cols t`（feed 或终端回复）同样
  产生 kind 3。多次 SIGWINCH 合并为一次事件。
- `feed` 把字节注入解析队列（上限 4096，超限返回 5 且不部分
  写入），供测试与上层转发输入；不经过 fd。
