# Cloud Shell SLA 正确性修复（2026-12-29）

## 基线与边界

- 新目录 `/home/sonygodx/slafix/`，未修改原工作目录。
- `ocaml-sci` 基于 `xiaomao-sla=eef282b04083a732c375f4b39b4455d4af2954ad`，epoch74。
- 修复分支 `cloudshell-sla-fix`，使用 `gcp1` SSH 推送，不改主线。
- `ocaml-sa`、暂停中的 OCOC 和 bob `src/` 均不修改；不查证明。
- 本地只做小规模原生回归/子集；全量 test_sla、defcache 在 GHA。

## 已复现与修复

1. **dyn Fn 借用捕获返回不受寿命检查**：epoch74 能编译 `make(x: &i32) -> Box<dyn Fn>`，仅提示 env 泄漏。堆 env 保存的是借用地址，并不延长 pointee 寿命。前端记录捕获借用 provenance，直接/别名/嵌套/Vec/struct 返回保守拒绝；不逃逸的借用捕获及自有 Vec 捕获仍允许。这不是完整的 dyn 寿命系统。
2. **struct-update 覆盖 Box/RefCell 字段丢失释放**：`Box<Rc<i32>>` 原生反例得到 strong_count=3，预期2。原代码释放 struct/enum/Vec/Rc 覆盖值，却遗漏 Box/RefCell/数组/集合/String。先快照旧槽、写新值、释放旧槽一次；Box/RefCell 引用计数反例恢复为2。
3. epoch升至75，防止复用旧输出缓存；GHA 加入独立分支触发和原生回归步骤。

## 本地实测

工具链 OCaml 4.14.1，Dune 3.14.2（临时 bootstrap），`dune build -j2 bin/main.exe test/test_sla.exe test/sla_def_cache_test.exe` 成功。

`python3 tools/slafix_regressions.py`：**21 passed; 0 failed**。
正例原生 exit42、stdout空；负例必须编译失败且包含 `borrowed capture`，不是仅看非零退出。

`test_sla.exe --only-slabob` 初次修复后 **281 passed; 0 failed**。最终重跑日志在 `/tmp/opencode/slafix-slabob-final.log`，以实际尾部结果为准。

`git diff --check` 成功。未在本地跑全量测试，未声称 GHA 全绿。

## 尚未闭合，禁止宣称全部修复

- 第二批复现并封锁借用捕获 block-result 逃逸，epoch升至76；14个原生回归与slabob 281/0通过。dyn env 仍按现有实现每次带捕获 coercion 泄漏；写入外层变量、经参数转发/未知调用传播仍需反例与完整 provenance 检查。
- 第一批 `07cfbf4` GHA run https://github.com/layola13/ocaml-sci/actions/runs/52446175011 success。
- 第二批 `df04c2f` GHA run https://github.com/layola13/ocaml-sci/actions/runs/52446830867 success；native/test_sla full/defcache full均success。
- 第三批epoch77：普通block/if/for内局部借用dyn写入外层Box/Vec响亮拒绝；生成dyn pair的return-view摘要传播捕获参数，阻止经forward函数绕过；21原生回归通过，自有捕获外层赋值与forward仍exit42。dyn env泄漏尚未修复。
- struct-update 数组/集合/String 新分支需进一步覆盖，深释放/双释/imported macro/weak 同名仍需系统性原生验证。
- 两个 `extend_from_slice`（range与借用参数）反例 epoch74 和75 均 exit42，不能据旧文档推断仍有同一 bug，也不能据这两例宣称全部正确。
- bob 整程序 compile+run、274 crates 执行证据、1042 tests sweep、framed字节等价、cap后端契约、cold38均未验收。
- SA mem2reg只读复现/移交，不能修改后端；OCOC保持暂停；空分支删除未授权、不删除远程分支。
- slabob移植线与demos线分叉未合并；新增目录中的demos分支仅作只读语料。
- 旧审核表仍是11:37时点快照；本次现核 SLA=`eef282b`、wasm=`9d8839c`，不可冒认他人内部进度。

## 审核结论

95/97 demos只能证明该语料的原生编译执行，不推出bob或任意组合形正确。GHA冷编61.586s只能标明特定语料、机器、jobs4和开关，不可外推本地性能。md5相等是同环境产物门，不代替执行差分。framed保留opt-in且默认关；cold38属于SA后端优化，在本次禁止修改SA约束下不实施。&mut返回冻结不解除，warning不能充当生命周期/并发/证明正确性的替代品。
