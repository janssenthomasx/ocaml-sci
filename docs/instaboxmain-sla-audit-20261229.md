# Instabox Main SLA / bob 修复记录

## 第一节：安装与独立基线

- 工作仓库：`/data/workspace/ocaml-sci`；分支：
  `instaboxmain-sla-audit-20261229`；基线：`c41e562c3c5405d9e908bbe7001c52a6090ae118`，epoch79。
- OCaml 4.14.1（opam）；Dune 3.17.2（Debian 包）。
- `opam exec -- dune build -j2 bin/main.exe test/test_sla.exe test/sla_def_cache_test.exe`：exit0。
- 本地四例：`dyn_drop_rc dyn_drop_nested dyn_borrow_forward update_box_rc`：
  **4 passed; 0 failed**；正例真实原生 exit42，负例拒绝且包含 `borrowed capture`。
- bob 只读语料：`layola13/slabob` 的 `xiaomao-slabob=8723312`。
  直接执行 `build /data/workspace/slabob/src/main.rt --cold -o /data/tmp/opencode/bob-sla`：
  exit1，2.828s，853 条 warning，首错 `main.rt:278:1 expected a struct/enum value`。
  **bob 整程序尚未编译成功，不以 demo 通过替代验收。**
- GitHub 公开 API 已核基线全量运行：
  https://github.com/layola13/ocaml-sci/actions/runs/52452624097 ，
  head=`c41e562c3c54`，completed/success。该结果只证明基线。
- 本分支新增 `instaboxmain-*` push 触发 GHA 全量测试。
- 约束：不改 SA 后端、bob 源码、暂停的 OCOC；不查 Rattle 证明；
  `&mut` 返回冻结；本地只做小批量、全量仅 GHA；每节提交推送，不强推或改主线。

## 验收目标

SLA 直接编译未修改的 bob crate 根，生成原生可执行文件；随后验证运行冒烟。
当前未达成。性能、framed/cap、分支删除等不以越过禁改边界的方式处理。
