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

`python3 tools/slafix_regressions.py`：epoch78 **32 passed; 0 failed**。
正例原生 exit42、stdout空；负例必须编译失败且包含 `borrowed capture`，不是仅看非零退出。

`test_sla.exe --only-slabob` 初次修复后 **281 passed; 0 failed**。最终重跑日志在 `/tmp/opencode/slafix-slabob-final.log`，以实际尾部结果为准。

`git diff --check` 成功。未在本地跑全量测试；第一、二批 GHA 已成功，第三、四批须分别确认。

## 第四批：dyn 捕获环境所有权（epoch78）

- epoch77 对照：`dyn_drop_rc/nested/vec/overwrite/forward/fresh_arg/loop` 七个原生反例均 exit3，闭包死亡后捕获 Rc strong_count=3，而预期1。fn-item空环境正例exit42。
- `sla_lower.ml` 为环境分配8字节引用计数头，临时env字段直接转移，不重复深复制；pair深复制retain，销毁release，最后引用通过vtable第二槽调用类型化capture destructor，释放内部Rc/Box/Vec/嵌套pair后调用sa_mem_free释放环境基址。
- `sla_mono.ml` 的invoke wrapper借用pair，不在每次调用中建立拥有副本；Box dyn参数拥有复制在callee退出时销毁，^借用参数不销毁；新鲜Box dyn参数直接转移，避免遗留调用端临时。`SLA_MOVE=0`仍强制转移生成的新鲜dyn pair（所有权必需，不是可选优化）。
- 新增11例：重复调用、嵌套、Vec复制、覆盖、forward、fresh参数、循环、fn-item、返回、struct-update、^借用参数。epoch78最终native **32 passed; 0 failed**；slabob **281 passed; 0 failed; 0 skipped**、exit0，日志`/tmp/opencode/slafix-slabob-epoch78.log`。Dune三目标构建和git diff --check成功。
- `SLA_MOVE=0`的6例native子集已通过；GHA新增该独立步骤。
- 已生成SA的`check`：`OK (292 instructions, gas 291)`；可见drop vtable槽及sa_mem_free(base)。所有后端文件零改动。
- 4MiB堆压力实验：epoch77捕获数组循环确实exit235（arena exhausted）；本修复版3/5/15秒内未完成，不能记为通过或证明所有heap churn闭合。该探针仅留在/tmp/opencode，不加入正常回归；需后续二分定位，禁止据此声称整体目标完成。

## 尚未闭合，禁止宣称全部修复

- 小堆压力已定位为独立SA后端问题：17指令无dyn原生反例direct超时（sa_heap_mt偏移+1锁循环）、GNU as exit235（free约4MiB却16字节分配失败，core_live下溢）；epoch77/78该对象字节一致。详见`docs/slafix-heap-pressure-20261229.md`；禁改SA，未修后端。
- 第四批5721258已gcp1推送，其GHA52450438672及第三批52447891743最终cancelled，不能算全量通过。
- 后端诊断提交8561c3d的GHA https://github.com/layola13/ocaml-sci/actions/runs/52451551883 最终failure：native、SLA_MOVE=0、defcache full均success，test_sla full失败。匿名下载job日志403，公开annotation只有exit1，无失败测试名；未假设本批修复已解决该失败。后续GHA将保留完整suite并把FAIL行公开为annotation。

- 第二批复现并封锁借用捕获 block-result 逃逸，epoch升至76；14个原生回归与slabob 281/0通过。dyn env 仍按现有实现每次带捕获 coercion 泄漏；写入外层变量、经参数转发/未知调用传播仍需反例与完整 provenance 检查。
- 第一批 `07cfbf4` GHA run https://github.com/layola13/ocaml-sci/actions/runs/52446175011 success。
- 第二批 `df04c2f` GHA run https://github.com/layola13/ocaml-sci/actions/runs/52446830867 success；native/test_sla full/defcache full均success。
- 第三批`84f6dd5`已推送：普通block/if/for内局部借用dyn写入外层Box/Vec响亮拒绝；生成dyn pair的return-view摘要传播捕获参数，阻止经forward函数绕过；21原生回归通过，自有捕获外层赋值与forward仍exit42。GHA https://github.com/layola13/ocaml-sci/actions/runs/52447891743 记录时仍in_progress（apt步骤）。
- struct-update 数组/集合/String 新分支需进一步覆盖，深释放/双释/imported macro/weak 同名仍需系统性原生验证。
- 两个 `extend_from_slice`（range与借用参数）反例 epoch74 和75 均 exit42，不能据旧文档推断仍有同一 bug，也不能据这两例宣称全部正确。
- bob 整程序 compile+run、274 crates 执行证据、1042 tests sweep、framed字节等价、cap后端契约、cold38均未验收。
- SA mem2reg只读复现/移交，不能修改后端；OCOC保持暂停；空分支删除未授权、不删除远程分支。
- slabob移植线与demos线分叉未合并；新增目录中的demos分支仅作只读语料。
- 旧审核表仍是11:37时点快照；本次现核 SLA=`eef282b`、wasm=`9d8839c`，不可冒认他人内部进度。

## 审核结论

95/97 demos只能证明该语料的原生编译执行，不推出bob或任意组合形正确。GHA冷编61.586s只能标明特定语料、机器、jobs4和开关，不可外推本地性能。md5相等是同环境产物门，不代替执行差分。framed保留opt-in且默认关；cold38属于SA后端优化，在本次禁止修改SA约束下不实施。&mut返回冻结不解除，warning不能充当生命周期/并发/证明正确性的替代品。

## 第五批：深释放、借用重复释放与复制边界（epoch79）

- `release_owned_locals`：所有按值Box/RefCell参数在退出时释放深复制/转移的payload及block，过去只释放Rc/dyn，导致Box<struct/Vec/Box/array/enum>泄漏。
- 同一入口排除`^`借用参数：旧Box<Rc>/RefCell<Rc>参数错误减少调用者的Rc计数，重复借用原生失败；现不释放借用块。
- `lower_arg`：新鲜Box/RefCell参数直接转移，避免遗留无名原始block；命名binding仍深克隆，借用仍传原地址。
- `aggregate_home_mv/lower_vec_value_mv/copy_or_move_*`：独立追踪fresh所有权；SLA_MOVE=0时深复制后释放源临时值。dyn仍保留强制新鲜转移。
- `release_overwritten`：按值Box/RefCell参数覆盖时释放旧块；Box赋值改走完整payload深克隆，旧代码仅alloc8/word-copy导致大payload截断、Rc浅别名；RefCell返回SA签名正确为ptr，不再void。
- 新增15个`test/slafix/deep_drop_*.sla`：参数、fresh、forward、重复借用、Vec复制、返回、数组/enum、循环、field参数、覆盖、Box完整字段赋值和RefCell返回。
- epoch78原生对照15例：**2 passed; 13 failed**；修复后全部15例native exit42/空stdout。命名Box源保持可读、field消费保持既有禁止再次读取策略，源slot仍随owner清理。
- 最终`python3 tools/slafix_regressions.py`：**47 passed; 0 failed**；GHA同款SLA_MOVE=0（15 deep + 6 dyn）：**21 passed; 0 failed**。
- `test_sla.exe --only-slabob`：**281/0/0**；新增`--only-face3`只运行既有5条所有权测试，**5/0/0**；既有`--only-z2` **10/0/0**（本批中间验证）。本地没有跑全量。
- Dune三目标构建成功；生成deep_drop_box_assign的SA check **OK (317 instructions, gas 317)**；git diff --check通过。SA后端及bob src零修改。
- GHA新增公开FAIL注释，仅提高可读性，仍执行完整test_sla并保留真实退出码，defcache继续独立运行；新run须实际成功后才宣称本批全量验收。

## 第六批：dyn invoke 生成调用借用一致性（epoch80）

- 第五批`c0da83b`已推送；GHA [52454301162](https://github.com/layola13/ocaml-sci/actions/runs/52454301162) **failure**。构建、native47、moves-disabled21和defcache full均success；test_sla full唯一公开失败为`closure alias`，生成调用未满足`__dyn_pair`的`&place`签名。
- `sla_mono.ml`三个生成invoke调用路径（dyn binding、pop/iter binder、computed callee）均显式传`Ref pair_arg`。保持wrapper借用、不创建拥有副本，不放宽普通SLA借用参数检查。
- 新增`dyn_call_alias/box/field/binder`四例：plain alias、plain Box和plain iter binder在修复前均编译失败；field调用仅在既有rattle兼容语法下允许。修复后四例原生exit42、空stdout。
- `python3 tools/slafix_regressions.py` **51 passed; 0 failed**；`SLA_MOVE=0` GHA同款25例 **25 passed; 0 failed**。原始GHA失败源程序原生编译exit0、执行exit0、stdout精确`2,42\n`。Dune三目标和`git diff --check`成功。
- 本批全量仅在新GHA执行，尚未宣称验收。宏重复释放及weak同名的初步探针见下一批待办，不据局部通过推出系统性闭合。
