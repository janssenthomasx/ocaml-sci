# notty+uutf 加入原生 TUI std 评估（2026-12-18，relay 62128）

## 结论

**不引入。** notty+uutf 不作为 `sa_std_tui_*` 的运行时依赖（interp 与
ASM 两路都不加）；只借鉴其四个缺口（宽字符/grapheme、bracketed
paste、resize 事件、光标定位 + 渲染合并）以增量 extern 形式补进现有
core。ococ 以 notty+uutf 为唯一第三方运行时库是其宿主侧选择，不能平移
到本仓的原生目标。

## 决定性理由：原生目标里没有 OCaml 运行时

- 本仓目标是 x86-64 ASM 独立二进制（`as`/`ld` 直链），生成程序里没有
  OCaml 运行时，notty（OCaml 库）无处链接。所谓「加入原生 TUI std」
  只能是：(a) 只换 interp 侧实现，ASM 侧仍手写——直接打破
  `docs/TUI.md` 的双路同语义、渲染字节流逐字节一致不变量，测试
  （tui 75 项校验 + pty 双路）要拆成两套期望；或 (b) 把 notty 语义在
  ASM 里重实现——那 notty 本身没有被用上，只是规格参考，不构成依赖。
- 现依赖面为零第三方：`dune-project` 只要求 ocaml>=4.14，
  `lib/dune` 只链 unix。本机无 opam、无 notty/uutf 安装（apt OCaml
  4.14.1），引入即新增构建可复现性风险；notty 上游 0.2.3（2022）另有
  notty-community 0.2.4 分叉，选型与维护状态不稳。许可证（ISC）不是
  障碍。
- uutf 单独无价值：上游已声明 OCaml 4.14 起标准库自带 UTF 编解码、
  鼓励迁移；本仓两路已有手写 UTF-8 解码/编码且字节一致。

## 渲染面对比

| 面 | sa_std_tui 现状（lib/tui.ml 424 行 + lib/tui_asm.ml 1935 行） | notty |
|---|---|---|
| 模型 | 可变单元格缓冲，set_cell/write_text 随机写，16 会话，尺寸与 tty 解耦（1..512x1..256） | 不可变 image 代数组合（横/纵/叠、裁剪、pad、tabulate），无随机写 |
| 渲染 | diff 逐格绝对定位+全 SGR 复位，真彩 0xRRGGBB+默认色哨兵，7 种 attrs；render 到调用方缓冲、容量不足返回 9 且不提交 diff、可重试；flush 未 enter 可用 | Term.image 全屏重绘，内部优化（跳格/清行尾/相对移动，带宽更省）；无 render-to-buffer/容量协议 |
| 宽字符 | 宽字符按 1 格计，调用方排版（已文档化缺口） | grapheme cluster + tty_width_hint，CJK/emoji 宽度与裁剪半格替换 |
| 会话 | enter/leave 幂等、状态码（非 tty=8 等）、链接按需（只声明 supported 不拉核心） | Term.create 独占 IO、异常报错、dispose 自动清理、光标定位 API、Cap ansi/dumb |
| 组合层 | 无（应用自己排版） | image 代数即组合层，这是 notty 真正的增量 |

## 输入面对比

| 面 | sa_std_tui 现状 | notty |
|---|---|---|
| 键 | CSI/SS3/Alt、F1..F12、Backtab、方向/Home/End/PgUp/PgDn/Insert/Delete、Ctrl 字母、mods 位 | 同级覆盖（special/ASCII/Uchar + Meta/Ctrl/Shift） |
| 鼠标 | SGR 1006 按下/释放/拖动/滚轮+mods | 按下/释放/拖动（释放不辨按钮）；community 版另有 hover |
| 超时/注入 | poll_event(timeout_ms) + feed 字节注入（可测、转发） | event 阻塞 + pending 探测；无超时参数、无 feed |
| paste/resize | 无 bracketed paste；无 SIGWINCH 事件（resize 只能调用方调） | bracketed paste Start/End 事件；SIGWINCH 转 Resize(cols,rows) 事件 |

即：notty 在输入面只多 paste + resize 两项，在渲染面多组合代数、
grapheme 宽度、光标 API 与带宽优化；其余与现有 core 重叠，且缺
feed/render-buffer/超时/多会话/状态码这些已交付且被测试钉住的面。

## 替代成本（若强行换 interp 侧）

适配层约 300-500 行（单元格缓冲每帧重建 image、事件翻译、异常→
状态码）+ dune/opam 依赖 + tui 测试期望分叉；收益仅 grapheme 宽度
与 paste/resize，且与 ASM 路永久分歧。净负。把 image 代数做进
SA 层组合库（fill/box/blit/measure over 现有 cell core）才是同等
收益的正确落点，零第三方。

## 接口设计建议（增量，不动现有 15 extern）

1. supported 标志扩展：16 bracketed paste、32 resize 事件、
   64 宽字符排版；旧程序探针兼容。
2. 新 extern：sa_std_tui_set_cursor(h, x, y, visible)；
   sa_std_tui_measure_text(&text, len, &out_cells)（grapheme 宽度，
   与 write_text 共用宽度表，两路同表生成）。
3. 事件 kind 扩展：3 resize（x=cols,y=rows，SIGWINCH 驱动）、
   5 paste 开始、6 paste 结束；enter 序列加 bracketed paste 开关。
4. 渲染合并优化：同 attrs 连续格合并 SGR、相邻格免绝对定位；
   字节流变化需双路同步改并更新 tui 测试期望，单独立项。
5. 宿主侧工具（如编译器自身 UI）若想用 notty，隔离为可选工具库，
   不进 lib/dune 核心、不进生成代码。

## 证据

- docs/TUI.md（ABI 与双路一致不变量）；lib/tui.ml、lib/tui_asm.ml；
  test/test_sci.ml tui_src（75 项校验）与 test_tui_pty 双路。
- notty 0.2.3 / notty-community 0.2.4 文档（ocaml.org）：image 代数、
  Unescape 事件、Term.create/event/pending/cursor、grapheme 与
  tty_width_hint 限制说明；uutf 上游迁移提示（OCaml 4.14 标准库）。
- 本机核查：dune-project 仅 ocaml>=4.14，lib/dune 仅 unix，
  无 opam/notty/uutf。
