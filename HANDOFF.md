# SLA修复交接（2026-12-29）

## 1. 当前总目标与验收标准
修复用户审核文档中的所有可复现问题，正确性优先；每个完成批次提交并用gcp1 SSH推送到layola13/ocaml-sci的cloudshell-sla-fix；原生回归通过且GHA全量绿才宣称该批验收。全部目标尚未完成。

## 2. 已完成改动清单
- 新建/home/sonygodx/slafix/，下载ocaml-sci（xiaomao-sla=eef282b）、slabob（demos分支=e3b26d1）、ocaml-sa（main=cb08d6c）、ococ（cat-sla-overwrite=740a0c5）。后三仓只读，无改动。
- ocaml-sci当前分支cloudshell-sla-fix，第一批07cfbf483ccd42e50d70021d69903993eb91261f已提交推送。
- lib/sla/sla_lower.ml：ty_can_carry_view把__SlaDynFn标为可携带借用；aggregate_view_origins为生成的__sla_dyn_pair_捕获Ref/Mut_ref/Slice记$dyn: provenance；check_aggregate_return_escape保守拒绝借用捕获返回，覆盖Box/RefCell/Rc，保持不逃逸借用/自有捕获允许。
- lower_struct_lit修复struct-update覆盖Box/RefCell/数组/集合/String槽时遗漏释放；Box<Rc>与RefCell<Rc>计数回归为2，基线为3。
- 第二批lower_block_into保留内层view registry到tail检查，保守拒借用dyn block-result；14个原生回归、slabob281/0通过。版本epoch76，准备提交推送（本文件与第二批一起提交，以git log确认实际SHA）。
- test/slafix/*.sla共14例；tools/slafix_regressions.py原生编译执行/精确负例诊断脚本。
- .github/workflows/sla-full-test.yml添加cloudshell-sla-fix push触发、原生回归、完整test_sla与defcache（独立运行）。
- docs/cloudshell-sla-fix-20261229.md：本次结果与未闭合清单；旧审核快照不覆盖。

## 3. 已运行验证与真实结果
- OCaml4.14.1，Dune3.14.2临时bootstrap：/tmp/opencode/slafix-tools/dune-3.14.2/dune.exe。
- dune build -j2 bin/main.exe test/test_sla.exe test/sla_def_cache_test.exe成功。最后epoch75构建通过，epoch76只变版本常量，接手需重建。
- python3 tools/slafix_regressions.py：14 passed; 0 failed；正例真实native exit42/空stdout，负例编译拒且含borrowed capture。
- ./_build/default/test/test_sla.exe --only-slabob：281 passed; 0 failed; 0 skipped，/tmp/opencode/slafix-slabob-block.log，rc文件=0。
- git diff --check通过；三只读仓git status --short均空。
- epoch74原生反例：dyn借用返回compile=0（不安全但一次native exit42不能证明安全）；update_box_rc native exit3（预期42，计数3 vs2）；extend_slice/extend_slice_param均42，未复现旧文档垃圾值。
- 07cfbf4已SSH推送，git ls-remote远程头一致。GHA https://github.com/layola13/ocaml-sci/actions/runs/52446175011 最后in_progress（apt步骤），尚无全量结果。未在本地跑全量。

## 最新继续进度
- 用户明确要求当前会话继续，不开新会话；每完成一批提交推送。
- 第二批df04c2f49e3bc230fbf713b86094a0a295b458ee已推送，全量GHA 52446830867 success（native/test_sla/defcache全部success）。
- 第三批epoch77：lower_stmts_gen检查内层借用dyn逃逸至外层Box/Vec/if/for；ensure_ret_view传播生成pair捕获参数，阻止forward绕过。21原生回归、slabob281/0通过。准备提交推送，以git log为准。
- dyn env泄漏仍未修复，是下一正确性优先事项。

## 第四批最新状态（优先于上文历史快照）
- 第三批84f6dd5已提交推送；GHA52447891743仍in_progress，apt步骤未结束。前两批GHA均success。
- 第四批epoch78：引用计数dyn env，pair copy retain/last-drop释放captures与env；invoke wrapper借用pair；fresh Box dyn参数转移，参数副本callee释放且^借用不释放；SLA_MOVE=0也转移fresh pair以平衡引用数。
- 文件：lib/sla/sla_lower.ml、lib/sla/sla_mono.ml、lib/compiler_version.ml、tools/slafix_regressions.py、test/slafix/dyn_drop_*.sla（11例）、.github/workflows/sla-full-test.yml、本报告和docs/cloudshell-sla-fix-20261229.md。第四批提交SHA以git log为准。
- epoch77对照7例exit3；修复后全部Rc计数恢复1并exit42。epoch78最终native32/0、SLA_MOVE=0六例6/0、slabob281/0/0 exit0（/tmp/opencode/slafix-slabob-epoch78.log），Dune三目标构建和git diff --check成功。生成SA检查OK(292 instructions, gas291)。
- 未闭合：4MiB堆pressure捕获数组循环，旧版OOM235，新版3/5/15秒timeout；不能宣称heap churn通过。临时探针/tmp/opencode/slafix-dyn-churn.sla、slafix-churn-medium-new等，不将压力探针加正常回归。
- 下一步先查本批GHA并修失败，再小规模二分pressure超时；随后深释放/别名/宏/weak/struct-update扩展及bob首墙。SA后端禁改、OCOC暂停、bob源码只读，全量只跑GHA。

## 小堆压力定位更新
- 第四批5721258已提交并gcp1推送，GHA52450438672 pending；第三批52447891743仍in_progress（apt）。
- 压力512次通过1024超时；GDB定位direct对象sa_heap_mt读取+1，误取freelist字节进入heap锁；GNU as消除锁但依然OOM235和core_live下溢。
- 新增test/slafix/sa_heap_pressure_probe.sa（17指令无dyn）、tools/slafix_heap_probe.py（预期当前exit1的诊断器）、docs/slafix-heap-pressure-20261229.md（完整证据）。epoch77/78该SA对象字节完全一致。
- 禁改SA约束下本问题阻塞，未修改任何SA后端文件。不能以扩大堆/删测试/静默换后端冒充修复；需SA负责方修direct RIP-relative位移和独立runtime reuse/count缺陷，再原生验收。
- 下一步查两批GHA，不将当前诊断失败算作通过；其余SLA深释放/宏/weak/bob事项仍待修。

## 4. 未完成事项与下一步第一条指令
1. 先git status/log确认epoch79提交及远程头，查询最新GHA。8561c3d的52451551883已failure（native/moves-disabled/defcache success，test_sla full fail）；第三/四批run已cancelled。新workflow将FAIL行公开为check annotations，可匿名查询失败名，再小批复现修复；不得本地全量或关闭失败测试。
2. 当前15个deep_drop原生回归已修并加入runner；先复用47 native及21 moves-disabled子集，不重复旧批。SA小堆17指令反例仍0/2失败，禁改后端只能移交；完整dyn/aggregate所有权、深释放组合仍未全验收。
3. 扩大struct-update数组/集合/String、宏双释/weak同名原生回归，再小批bob整程序复测首墙。274执行证据、1042sweep、framed/cap/cold38、分支收敛均未完成。OCOC保持暂停，bob src零修改。

## 5. 关键约束与已排雷结论
- 用户定版：不动SA编译器，SLA生成SA文本自由；&mut直接/间接返回冻结；bob src零改动；不查Rattle证明；全量GHA，本地小批/子集/二分；正确性优先。
- 用户最新要求：每次完成提交，最终cloudshell-sla-fix分支，gcp SSH key提交推送。不强推、不动主线、不创建PR或删远程分支。
- 推送命令：GIT_SSH_COMMAND='ssh -o BatchMode=yes -o IdentitiesOnly=yes -i /home/sonygodx/.ssh/gcp1' git push git@github.com:layola13/ocaml-sci.git HEAD:refs/heads/cloudshell-sla-fix。
- /home/sonygodx旧目录有用户工作，不碰；本次主仓路径/home/sonygodx/slafix/ocaml-sci。
- 临时epoch74对照二进制/tmp/opencode/slafix-epoch74.exe，仅native对照；禁--run-file。工具临时文件可能重启丢失。
- mem2reg疑点只能前端避开/只读SA探针，禁止修改emit_asm等SA文件。cold38也是SA后端优化，当前不能实施。OCOC不推进。
- 历史dyn env泄漏已在epoch78修复所测形状，不能外推完整所有权；95/97 demos不能推出bob通过；GHA61.586s不能推出本地或新树达标；md5相同不能替代执行差分。
- 工具工具调用约78~80轮安全交接点，继续前请新会话。

## 第五批最新状态（优先于所有历史快照）
- epoch79：Box/RefCell所有payload参数退出及覆盖deep-drop，^借用不drop；fresh参数转移；SLA_MOVE=0 fresh aggregate/Vec复制后释放源临时；Box assignment完整payload克隆；RefCell return ptr ABI。
- 修改lib/sla/sla_lower.ml、lib/compiler_version.ml、tools/slafix_regressions.py、test/slafix/deep_drop_*.sla（15例）、test/test_sla.ml（--only-face3既有子集入口）、.github/workflows/sla-full-test.yml（21 moves-disabled及全量FAIL annotations）、docs/cloudshell-sla-fix-20261229.md、HANDOFF.md。
- epoch78原生对照15例2通过/13失败；本批native47/0、SLA_MOVE=0的15 deep+6 dyn=21/0、slabob281/0/0、Face3既有5/0/0、Z2既有10/0/0；Dune三目标成功，SA check317/317、diff check成功。
- 本批提交/推送SHA以git log和远程头为准；GHA未全量验收。旧8561c3d GHA全量test_sla失败，匿名日志403，下一run公开annotations将给真实失败名。后端小堆仍阻塞，不修改SA。

## 第六批最新状态（优先于所有历史快照）
- 第五批c0da83b已推送、远程头一致、当时工作树干净；GHA52454301162 failure。构建/native47/moves-disabled21/defcache full success；test_sla full唯一公开失败closure alias：argument for & parameter '__dyn_pair' must be a ref argument (&place)。
- epoch80：lib/sla/sla_mono.ml三个生成invoke调用入口显式Ref pair_arg，保留借用wrapper，未放宽用户&place检查。新增test/slafix/dyn_call_alias/box/field/binder.sla，runner共51例；workflow moves-disabled共25例。
- Dune三目标成功、native51/0、SLA_MOVE=0 25/0、原始GHA失败源native exit0/stdout精确2,42\n、git diff --check成功。本批提交/推送SHA及新GHA须以git/API核实，不能宣称全量通过。
- 初步宏探针：Box/RefCell重复按值调用exit42；重复push Rc/Box明确UseAfterMove拒绝，尚需持久化回归。同名普通helper三个SLA object命名空间链接exit42。
- 新复现：两个SLA object显式extern定义same，ld成功且仅交换对象顺序就native exit10/32；nm显示same和sa_f_same均weak。禁改SA后端，下一步检查SLA生成SA或前端链接校验能否响亮拒绝真实重复导出，不把全部weak符号一刀切，也不冒称已修。
- 下一步：先提交推送第六批并查询新GHA；期间独立推进宏/weak回归与可修改SLA问题，仍不本地全量、不动三只读仓和bob src。

## GPT 独立审核批（2026-12-29，优先于历史快照）
- 当前隔离仓库 `/tmp/opencode/sla-review-20261229`，基线 `22f8640e85c3405d9729b8e44c94f4fadea51fe3`，独立分支 `gpt-sla-rattle-audit-fix-20261229`；本批提交/推送以 git 与 GitHub 记录为准，不覆盖历史 cloudshell 分支。
- epoch81：dyn 返回来源作用域/循环摘要修复；SLA Exe 多 unit 重复公开定义拒绝（普通 helper 不受影响）；Rattle 模块 span 来源诊断；Vec.clear/truncate 释放 Rc/aggregate interior；u128 运算 aggregate home 与无后缀参数字面量。
- 对照：dyn 新11例 epoch80 6/5→11/0；Vec 新4例 0/4→4/0；u128 新3例 1/2→3/0。新增18例默认与 SLA_MOVE=0 均18/0，link20/0，diagnostic+compat pairs15/0；既有 dyn27/0、deep/call24/0、views59/0、slabob281/0、face3 5/0。仅子集，本地未跑全量。
- fork 元数据改权限受限临时文件，避免长导出列表 pipe wait 死锁，缺失/不完整报告失败关闭；SA/asm 仍内存。framed 协议夹具不是实际 BEAR 后端验收。
- bob 基线 `689603988d84789473f795b675bbe93106859ee0` 的真实 conv.rt:278 strict 宏墙已越过，当前首错 `cli.rt:94:43 ref argument passed to plain parameter 'w'`，exit1；bob git status 干净。`rig.rt:168 -> &mut Bone` 为冻结＋零改动真冲突，不能偷偷放宽。
- 详细证据与逐项未闭合清单 `docs/gpt-sla-rattle-review-20261229.md`；原审核文档仅纠正过强结论和错位引用。全量仍仅本分支 GHA `sla-full-test`，绿灯前不宣称本批全量验收。
- 未闭合：完整 dyn/alias/drop/macro、cli 墙及 bob 编译运行、274执行/1042sweep、真实原子/线程与 framed。SA 小堆和 cold38 禁改阻塞；OCOC暂停，不查 proofs，不动主线、不强推。

## GPT 后续批 epoch82（最新）
- 第一批 `3ad4932` 已推送，远程 SHA 一致，GHA52510712443 completed/success：native69/0、moves-disabled43/0、link20/0、diagnostic15/0、test_sla全量1728/0/0、defcache774/0。全量仅GHA，未本地运行。
- cli.rt:94 缩减并修复：Rattle compat 显式 `&String` 传入 `&str`，只在 pstr 的只读 Ref 解包走已有借用pair ABI。native/按值String拒绝门和 &mut 冻结不放宽；cache epoch82。
- 新2例默认/move0各2/0（epoch80 1/1），诊断成对门19/0，views59/0、slabob281/0；未修改bob已推进到 `cli.rt:99:5 __SlaIoError has no method 'put_to'`，仍exit1。
- 本后续提交/push以git为准，不能使用第一批GHA绿灯替代epoch82验收。下一步查后续GHA，并小规模缩减io Error的Piece宏组合，SA与bob不改、proofs不查。

## GPT 后续批 epoch83（最新）
- epoch82 `545f7bc` GHA52511656657 completed/success，head已核对：native71/0、move0 45/0、link20/0、diagnostic19/0、test_sla全量1728/0/0、defcache774/0。此绿灯不覆盖epoch83。
- 修复命名引用 builtin trait 模板名含 `__` 的目标解析，借用参数派发恢复 Ref/Mut_ref 形状；只读不升级可变，let/match shadow 元数据隔离及块退出恢复。无bob/SA改动，无冻结放宽。
- 新9例默认/move0各9/0（epoch80 4/5），四正例实际执行，其余拒绝；跨模块与成对门diagnostic26/0、views59/0、slabob281/0、前批20例20/0、link20/0。cache83，GHA配置native80/move0 54。
- bob越过cli.rt:99，最新首错cli.rt:124:10 `expected a string, but 's' has type Box<ptr>`，仍exit1。下一步小规模缩减Box<String>只读借用，并查本批GHA；全量仅GHA，其他未闭合清单保持。

## GPT 后续批 epoch84（最新）
- epoch83 `1fcf939` GHA52514497074 completed/success，head核对：native80/0、move0 54/0、link20/0、diagnostic26/0、test_sla全量1728/0/0、defcache774/0；不覆盖epoch84。
- cli.rt:124的compat显式只读 `&Box<String>`（含Box链）通过Deref复用str借用pair；native、Ref_mut、按值String、非字符串Box门保留，Rc不扩展。新5例默认/move0各5/0，epoch80 2/3；诊断36/0、views59/0、slabob281/0、前批11/0、link20/0。cache84，GHA native85/move0 59。
- 临时Box和重复Rc<String>探针已有MemoryLeak门失败，不纳入安全验收、不压制；未修改SA/bob、不查proofs，&mut返回冻结保持。
- bob首错推进到cli.rt:132:21 expected struct/enum value in sla unit8（words!(s, '\n')），仍exit1。本批提交后查对应GHA，再小规模缩减该宏；全部文档问题仍未闭合。

## GPT epoch84 最终验收（当前最新）
- `bf913ac433144f215e2a80ea240714c823d0a4c6` 已提交推送，GHA52515857364 completed/success，head及全日志核对：native85/0、move0 59/0、link20/0、diagnostic36/0、test_sla全量1728/0/0、defcache774/0。epoch83 GHA52514497074也全绿；完整证据在独立报告。
- cli.rt:132缩减为char trait method：字面量先报aggregate，cast/binding报u32无方法。lexer char→无后缀Int_lit，parser char→U32，identity已丢；bob有u32和char两个Piece impl，不能仅加char alias导致canonical u32静默抢派发。下一步需字符身份设计与并存执行差分，本轮未修。
- 所有修复均在独立分支；不改主线、不强推、不合并分叉、不创建PR；SA/bob不改、proofs不查、&mut返回冻结不放宽、全量只GHA。bob仍未编译成功，全部文档问题不宣称闭合。
