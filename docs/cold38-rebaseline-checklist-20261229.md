# cold38-rebaseline-checklist 现核（2026-12-29 00:0x CST，muse104420，未构建）

小节名：**cold38-rebaseline-checklist**。低内存静态小节：只现核口径与
内存达 4GB 后第一批命令/判读，不本地构建、不跑全量。

## 现核（本轮实测，htch-runtime）

- 远端现核（ls-remote）：xiaomao-sla=67ea8927（epoch70，slabob r9r
  5e23cfd 合并，bear 同步 893034d 已并入，Vec.clear rattle_compat 门
  完好）；bear-ocaml-asm=893034d。**bear 合并这一步已完成，不再是
  rebaseline 的前置动作**——旧口径「先合 bear 0592f56（epoch52→53）
  再 rebaseline」作废。
- 旧 cold38 基线全部过期：38a 审计基线 f87a4d48/epoch31、38b–e
  审计基线 8b69f3f2、gate 修复基线 3b5d383a、cold37 1cde4536，
  与现主线 67ea8927/epoch70 差 39 个 epoch。行号、blob、md5 表
  （rollback-md5-table.json）一律不得再作判据，须在 67ea8927
  （或开建时更新的主线头）上重采。
- MemAvailable 本轮 107–142MB << 4GB 门：不合并、不构建、不跑
  编译器。ocaml 4.14.1 / dune 3.14.0 现核就绪。
- 静态自检本轮实跑全过（不起构建）：`bash -n cold38-exec.sh` OK；
  selfcheck38be SELFCHECK PASS（8 探针）；run_subset38a
  --self-check PASS（subset8 8/8 在盘，路径仍指
  framed-clean-20261226 树，文件实存）；md5gate38bc --self-test
  PASS。gate 双臂参数形态（gate <cut> <baseline> <candidate>）
  与 38c 三档 env + 38d comdat 档仍在脚本内，未退化。

## 内存达 4GB 后第一批命令（照序，任一红停在该步）

0. `tools/cold38/cold38-exec.sh preflight`
   判读：须打印 gate4GB=GO 且 ocaml/dune 版本行齐；WAIT 或缺
   工具链 = 不开建，报 muse，不降门。
1. 远端头复核：`git ls-remote origin refs/heads/xiaomao-sla
   refs/heads/bear-ocaml-asm`
   判读：xiaomao-sla 若已越过 67ea8927，rebaseline 基线改取
   当时头并在本件补一行新基线号，旧审计行号继续作废；bear 若
   有新头，先按 standing 规则同步合并、subset 过、推送读回，
   再回到本步（合并改变 emit 面，基线必须在合并后采）。
2. 基线构建（只建 baseline 一臂）：在主线头干净树
   `dune build bin/main.exe`，产物拷为 baseline exe 并记
   sha256 + 构建时 MemAvailable。
   判读：构建失败或单步静默约 120s = 停、记录、报 muse，
   不叠任何 38 刀；成功只证明基线可建，不证明冷编译达标。
3. 基线自证（同臂双跑）：`tools/cold38/cold38-exec.sh gate 38a
   <baseline> <baseline>`
   判读：subset8 12 轮 jobs1 SA_TIMING + r1/r6/r12 .o md5 须
   全等（同 exe 双跑不等 = 环境/非确定性问题，先修环境，
   不进 38a 编辑）；记 emit_asm 段中位为新基线计时，口径
   htch-runtime 本地，与 GHA 61.586s（jobs4）永不混比。
4. 重采静态面：在基线头重跑 38a–e 审计的 grep（Inline_asm.
   调用方、pure_callees、getenv 清单、loop_bonus），更新
   行号/blob/md5 表后才许编辑第一刀 38a。
   判读：任一刀的编辑面与旧审计不符（函数已改名/已删/调用方
   新增）= 该刀回审计重写，不临场改刀法。
5. 逐刀开建顺序不变：38a → 38b → 38c(+38d 顺带) → 38e，
   每刀 gate 双臂实跑（38c 另加 SA_SLOT_SHARE=1 /
   SA_NO_REGALLOC=1 / SA_COMDAT_HELPERS=1 三档 md5-only），
   md5 任一不等或计时中位 > baseline+1% 整刀回退，不连坐
   已过门刀；38e 编辑前先写死重复 label 策略二选一。
   判读：±1% 内记中性可留；全量 test_sla 走 GHA，本地只
   subset/二分。

## 边界

bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；AO-AV 忽略；
--run-file 禁用；本件 docs-only，epoch 不升。

## 01:00 整点预检 checkpoint（2026-12-29 01:0x CST，muse104506，未构建）

- epoch70 现核：远端 ls-remote xiaomao-sla=d7e536a7（本清单落盘
  提交，父 67ea8927）、bear-ocaml-asm=893034d；d7e536a7 树内
  `lib/compiler_version.ml` cache_epoch=70，67ea8927 为其祖先，
  bear 合并已含在内，无待合并前置。本地冷38树 b86db8ac 与
  d7e536a7 树内容零差异。
- 第一条命令预检 `tools/cold38/cold38-exec.sh preflight`：脚本
  在盘、bash -n OK，preflight 判读 gate4GB 阈值 4194304kB 并
  打印 ocaml/dune 版本，WAIT 时 gate 子命令直接 PREFLIGHT
  FAIL 退出不构建——与清单判读一致。本轮 MemAvailable 约
  95MB，未实跑 preflight 触发构建路径（只读预检），ocaml
  4.14.1 / dune 3.14.0 现核就绪。
- 第二条远端头复核命令预检：本轮实跑 ls-remote 两头成功
  （上），命令形态可用；开建时若 xiaomao-sla 越过 d7e536a7
  按清单改基线。
- 第三条基线构建预检：`bin/main.ml` 与 `dune-project` 在盘，
  `dune build bin/main.exe` 目标形态成立，未实跑（内存门）。
- 第四条同臂自证预检：cold38-exec.sh gate 子命令接受
  38a|38b|38c|38e + baseline/candidate 双 exe，缺参/不可执行
  即 exit 2，先 preflight 再 self-check/self-test 后才跑
  12 轮 tier；38c 三档 env（SA_SLOT_SHARE/SA_NO_REGALLOC/
  SA_COMDAT_HELPERS）md5-only 形态在脚本内未退化。
- 结论：第一批命令逐条形态全部预检通过，唯一拦路是内存门
  （约 95MB << 4GB）；内存达 4GB 照清单 0→5 顺序开建，
  任一红停在该步。bob 零改动、SA 未动、&mut 返回冻结、
  SAB 未动；本节 docs-only，epoch 不升。

## 02:00 第一批文件与 bear 893034d 合并面只读清单（2026-12-29 02:0x CST，muse104588，未构建）

- 远端现核（ls-remote）：xiaomao-sla=b5f5e712（epoch70，
  `lib/compiler_version.ml` cache_epoch=70）；bear-ocaml-asm=
  893034d；bear=58a2d663（另一分支，非 bear-ocaml-asm 头，
  已是 xiaomao-sla 祖先）。MemAvailable 本轮约 0.49–0.55GB
  << 4GB 门：不本地构建、不跑编译器，只读清单。
- 第一批文件面（b5f5e712 树，blob/字节现核）：
  `tools/cold38/cold38-exec.sh` 75b2f409/3265（可执行）；
  `check_rollback_md5_table.py` 98a2e4ba/2259；
  `rollback-md5-table.json` 44dded52/4265（旧基线表，只作
  格式参照，数值作废，见上）；
  cold38a-work：README  bcf46a6c/2733、md5gate38a.py
  e804b4a3/2546、run_subset38a.py 328488ef/5059、
  subset8.txt 31dd277a/888、probes 4 件；
  cold38bc-work：README 21020603/4734、md5gate38bc.py
  e804b4a3/2546（与 38a 同 blob）、subset8.txt 同上、
  probes 5 件；cold38be-work：selfcheck38be.py
  91f418a7/2105、probes 7 件。构建面：`bin/main.ml`
  070ee8af/147694、`dune-project` b078771e/849、
  `lib/compiler_version.ml` 3f55e867/21517、本清单
  0dc5f1be/5604。开建时若任一 blob 与此不符，先重核
  清单再跑第一批，不照旧表判读。
- bear 893034d 合并面（现核）：合并提交 39e6911e（epoch69），
  父 cba4f55a（xiaomao 侧）+ 893034d（bear 侧），共同祖先
  2a82854。bear 侧 2a82854..893034d 共 8 文件
  +2224/-422：`bin/main.ml`、`lib/emit_asm.ml`、
  `lib/emit_c.ml`、`lib/obj_encode.ml`、`lib/obj_parse.ml`、
  `lib/sa_regalloc.ml`、`test/obj_encode_test.ml`、
  `test/test_sci.ml`；合并结果对第一父多
  `lib/compiler_version.ml` 一行 epoch 记录，共 9 文件
  +2225/-423。重叠面 bin/main.ml + lib/emit_asm.ml 当时
  自动合并无冲突（39e6911e 提交说明）。893034d 已是
  b5f5e712 祖先（merge-base --is-ancestor 现核 YES，
  其后 132 笔），无待合并前置；cold38 逐刀编辑面
  （emit_asm 等）已含 mem2reg/coalesce/index-fusion
  （SA_MEM2REG/SA_INDEX_FUSION）后的形态，旧审计行号
  继续作废，须在开建头重采（清单第 4 步）。
- 合并后至 b5f5e712 仅 6 文件变动（本清单、
  compiler_version、sla_async/sla_lower/sla_mono、
  test_sla），bear 合并面 8 文件未再被改，清单 blob
  与合并面口径一致。
- 结论：第一批文件齐、blob 已钉、bear 合并面已清，
  唯一拦路仍是内存门；内存达 4GB 照清单 0→5 开建。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 03:00 epoch70 合并后审计基线重采清单（2026-12-29 03:0x CST，muse104670，未构建）

- 远端现核（ls-remote）：xiaomao-sla=cbe2e74d（epoch70，
  上一节 docs-only checkpoint，父 b5f5e712）、
  bear-ocaml-asm=893034d 已合并无待合并前置。
  MemAvailable 本轮约 470MB << 4GB 门：不本地构建、
  不跑编译器，只重采静态审计面；.o md5/计时基线
  仍须内存达 4GB 后照清单第 2–3 步实采，不得以本节
  静态数代替。
- 审计面文件钉盘（cbe2e74d 树，blob/字节/行/md5 前8）：
  `lib/emit_asm.ml` f4839b7a/3390162/145565/92022326；
  `lib/inline_asm.ml` 761c080e/50390/1095/4fdb7b03；
  `lib/compiler_version.ml` 3f55e867/21517/99/b9d42dd7
  （cache_epoch=70）；`bin/main.ml`
  070ee8af/147694/3731/22283436；
  `tools/cold38/cold38-exec.sh` 75b2f409/3265/65/2a53caf9；
  `tools/cold38/rollback-md5-table.json`
  44dded52/4265（旧表数值继续作废，只作格式参照）。
  与旧审计基线（epoch31：emit_asm md5 7bdde4aa、
  inline_asm md5 99358d5b）全不相同，旧行号一律作废。
- 38a 面重采：`recursive_funcs` 仍在
  `lib/inline_asm.ml:103`，唯一调用 `prepare` 内 :192；
  Call 边在 :117-119（defined 命中后 add edges/redges），
  defined 建表 :106-108、Kosaraju :123-166、
  prepare :168 起——与旧审计同形，stamp 只加 Call 分支
  的刀法不变。`Inline_asm.` 外部引用现共 3 处（旧审计
  2 处）：emit_asm :2812 expand_function、:144336
  prepare（SA_NO_INLINE 未设时）、新增 :145561
  profile_line（只读 plan 打印，不改 plan/recursive，
  38a 零影响，编辑后 diff 仍只许 recursive_funcs 内）。
- 38b 面重采：`pure_callees` 现建表 emit_asm :144959、
  填表 :145010、传参 :145077（emit_function 定义
  :2806），唯一消费者 :3084（cs_preserve_all 或
  has_body 且 pure 豁免）；旧行号 143398/2499 作废，
  stamp 只加 callers 收集处、impure 守卫不动的刀法不变。
- 38c 面重采：emit_asm/bin/inline_asm 三文件 getenv
  名共 58 个（含 bear 合并带入 SA_MEM2REG :2368
  默认开、SA_INDEX_FUSION :4050 默认开，与旧 15var
  清单不同，开建时 38c 上提清单须按此 58 名重核，
  不照旧表）；三档门变量在位：SA_SLOT_SHARE :3576、
  SA_NO_REGALLOC :3324、SA_COMDAT_HELPERS :145036。
- 38e 面重采：`loop_bonus` 字段 :243、loop_bonus_at
  建表 :2935、累加 :3005/:3011、消费 :2884/:2987/
  :3116/:3334/:3342/:3416/:3619/:3772/:4238 共 19 处
  引用；单遍化编辑面以此为准，重复 label 策略仍须
  38e 编辑前写死二选一。
- 结论：epoch70 合并后静态审计基线已重采钉盘，
  38a/38b 刀法同形、38c 变量面已变（58 名）、38e 面
  已列；唯一拦路仍是内存门，达 4GB 照清单 0→5
  开建并实采 .o md5/计时基线。bob 零改动、SA 未动、
  &mut 返回冻结、SAB 未动；本节 docs-only，epoch 不升。

## 04:00 第二批文件清单与合并面只读预检（2026-12-29 04:13 CST，muse104750，未构建）

- 远端现核（ls-remote）：xiaomao-sla=bebc7404（epoch70，
  上一节 docs-only checkpoint，父 cbe2e74d）、
  bear-ocaml-asm=893034d 未动，仍为 bebc7404 祖先
  （merge-base --is-ancestor 现核 YES），无待合并前置；
  cbe2e74d..bebc7404 仅本清单 +52 行，合并面 8 文件
  与第一批文件 blob 全部未变。MemAvailable 本轮约
  499MB << 4GB 门：不本地构建、不跑编译器，只读预检。
- 第二批文件面（bebc7404 树，blob 前8/字节现核）：
  probes 明细（第一批只记件数，本批逐件钉盘）——
  cold38a-work/probes 4 件：cycle3_dup.sa 758b2a24/884、
  dag_dup.sa 729d5902/656、dup_self.sa c5ab457f/461、
  mutual_dup.sa 2a9ddfae/732；cold38bc-work/probes
  5 件：上 4 件同 blob，另 dup_wide.sa a386fbe0/837；
  cold38be-work/probes 8 件：bc 5 件同 blob，另
  fwd_only.sa 7204b5fd/349、loop_back.sa f727a68f/461、
  loop_nested.sa 1d608463/655。三目录 probes 共 17 件、
  8 个 distinct blob，同名文件跨目录 blob 全等，
  无漂移副本。
- cold38 文档面（bebc7404 树）：docs/COLD38A_STATIC_
  AUDIT_20261227.md bf929b52/5134、cold38-gate-fix-
  20261227.md eff7238e/2580、cold38-rollback-md5-
  table-20261227.md 3d17fe08/3165、cold38be-static-
  audit-20261227.md 198d6bac/11571、本清单
  48ec2ee4/11322。旧审计/旧表数值继续作废，只作
  刀法与格式参照（见上文各节），开建判据只认
  03:00 节重采面 + 达 4GB 后实采 .o md5/计时。
- tools/cold38 全树共 28 文件（exec/check/table 3 +
  a-work 8 + bc-work 8 + be-work 9，subset8 与
  md5gate 跨目录同 blob），第一批 + 第二批已逐件
  钉盘，无未清单文件；开建时任一 blob 不符先重核
  清单，不照旧表判读。
- 结论：第二批文件齐、blob 已钉、bear 合并面未变，
  唯一拦路仍是内存门；内存达 4GB 照清单 0→5 开建。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 04:25 第三批 gate 工具语义面只读预检（2026-12-29 04:25 CST，muse104791，未构建）

- 远端现核（ls-remote，SSH deploy key + known_hosts 现核）：
  xiaomao-sla=4310c048（epoch70，上一节 docs-only checkpoint，
  本地同树 ec71b43a）、bear-ocaml-asm=893034d 未动且仍为
  祖先（merge-base --is-ancestor 现核 YES），无待合并前置；
  bebc7404..ec71b43a 仅本清单 +38 行。MemAvailable 本轮
  约 424MB << 4GB 门：不本地构建、不跑编译器，只读预检。
- subset8 语义面（cold38a/bc 同 blob）：8 件 .sla 绝对路径
  指向 framed-clean-20261226 树，本轮逐件实存现核全 OK，
  字节依次 push_crypto 25427、ai_tool_stream 36514、
  server_sse 45968、session_asset 64569、system_prompt
  78828、turn 102806、tool_patch 125044、worktree_wire
  172343（合计 650499B，升序梯度）；开建时任一缺失/字节
  不符先停，不换语料凑数。run_subset38a --self-check 本轮
  实跑 PASS（units=8、4 探针边集 OK、md5gate 自测 PASS、
  gate4GB=WAIT 如实打印）。
- run_subset38a --run 判读形态（只读核脚本，未实跑）：
  内存 <4194304kB 直接 REFUSE 返回 1；双臂交错轮序
  （奇轮 baseline 先、偶轮 candidate 先）默认 12 轮；
  每臂每轮 8 件逐个 `build-sla --cold --object --emit-obj
  --jobs 1 --timing`、SA_TIMING=1、剔除 OCAMLRUNPARAM/
  SLA_GC_MINOR_WORDS、单件 timeout 300s、rc 非 0 即 assert
  停；md5gate 只比 r1/r6/r12 三轮 .o 目录（rounds<12 时
  只比存在的轮，38c 三档 1 轮即只比 r1），任一不等
  assert 停并回退该刀。计时中位判读（±1%）在脚本外
  人工读 SA_TIMING 日志，脚本本身不判计时——开建时
  不得把 GATE PASS 当计时达标。
- md5gate 语义面（a/bc 同 blob e804b4a3）：按相对路径比
  *.o 集合与 md5，缺失/多余/不等/空集全 exit 1，
  --self-test 本轮实跑 PASS（等/差/多/缺/空五形态）。
  cold38-exec run_tier 在 run_subset 内置 r1/r6/r12 之外
  再以 bc 副本复比 r1 一次，tier 产物 runs/ 改名
  runs-<tag> 保留不互相覆盖；38a/38b/38e 只跑 default
  12 轮 tier，38c 跑 default 12 轮 + slotshare/
  noregalloc/comdat(38d) 三档各 1 轮 md5-only，
  38e 开跑前打印重复 label 策略须先二选一。bash -n
  本轮 OK，selfcheck38be 本轮实跑 PASS（8 探针 calls/
  back_edges/dup_labels 全符期望：loop_back 回边 1、
  loop_nested 2、fwd_only 0，其余 dup 探针回边 0）。
- 结论：gate 工具语义面已钉（语料 8 件在盘、双臂交错、
  r1/r6/r12 md5、计时判读在脚本外、三档 env 形态），
  唯一拦路仍是内存门；达 4GB 照清单 0→5 开建。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 04:35 第四批 38c getenv 全清单只读预检（2026-12-29 04:35 CST，muse104812，未构建）

- 远端现核：xiaomao-sla=fa651f4c（epoch70，上一节
  docs-only checkpoint，本地同树 5bf0b4f5）、
  bear-ocaml-asm=893034d 未动。MemAvailable 本轮约
  444MB << 4GB 门：不本地构建、不跑编译器，只读预检。
- getenv 直读面逐名钉盘（emit_asm/inline_asm/bin/main
  三文件 `getenv(_opt) "NAME"` 现核）：emit_asm 45 处
  40 名、inline_asm 8 处 8 名、bin/main 15 处 12 名，
  去重共 58 名（与 03:00 节计数一致，本批补全名单）：
  OCAMLRUNPARAM、SA_ALLOC_DIE、SA_ALLOC_OUTLINE、
  SA_ALLOC_ST_CENSUS、SA_ALLOC_ST_INLINE、
  SA_BATCH_SNAPSHOT_MB、SA_BOOL_TAG、SA_CLEAR_OUTLINE、
  SA_COMDAT_ALL_SLA、SA_COMDAT_HELPERS、SA_CONST_COMDAT、
  SA_CS_PRESERVE、SA_DCE、SA_DCE_STATS、SA_EXN_CHECK、
  SA_FUNCTION_SECTIONS、SA_HEAP_MB、SA_IMM32_MOV、
  SA_INDEX_FUSION、SA_INLINE_DEPTH2、SA_INLINE_EXPORTED、
  SA_INLINE_FALLIBLE、SA_INLINE_INDIRECT、
  SA_INLINE_MULTI_CALL、SA_INLINE_SINGLE_CALL、
  SA_INLINE_SLA_COPY、SA_MEM2REG、SA_MEMCPY_CALL、
  SA_MOVE_ELIDE、SA_MOVE_ELIDE_DEBUG、SA_MOVE_ELIDE_DLOCAL、
  SA_MOVE_ELIDE_FW、SA_MOVE_ELIDE_ZFILL、
  SA_NO_ALLOC_INLINE、SA_NO_ALLOC_ST_INLINE、
  SA_NO_COMDAT_HELPERS、SA_NO_FLUSH_ELIDE、SA_NO_INLINE、
  SA_NO_MODIFY_INLINE、SA_NO_REGALLOC、SA_OBJ_STATS、
  SA_PANIC_STUB、SA_PIN_CENSUS、SA_PROFILE、SA_REGALLOC、
  SA_RET_VOID、SA_SLOT_SHARE、SA_STRIP_DENSITY、
  SA_TICK_DEC_MEM、SA_WASM_EXN、SA_WASM_STAGE、
  SA_WORD_COPY、SA_ZERO_ELIDE、SLA_DEFCACHE、
  SLA_EXPECT_EPOCH、SLA_EXPECT_VERSION、
  SLA_FRAMED_BACKEND、SLA_GC_MINOR_WORDS。
  SA_PROFILE 三文件共读，其余跨文件重名仅此一例。
- default-on 形态现核：SA_MEM2REG（emit_asm:2368
  `<> Some "0"`，模块级 let 只读一次）、SA_INDEX_FUSION
  （:4050 同形态且受 mem2reg_on 门控）——38c 上提若把
  这两名改成启动期快照，语义须保持「未设=开、=0 关、
  其他值=开」，不得改成 =1 才开。三档门变量均为
  opt-in `= Some "1"`：SA_NO_REGALLOC :3324、
  SA_SLOT_SHARE :3576（另 bin/main:3661 strip 密度
  bundle 主动 setenv 注入）、SA_COMDAT_HELPERS :145036。
- cache-key 面与 38c 的交叉（本批新核）：bin/main
  :786-843 显式 cache-key 名单共 65 名，其中 31 名不在
  上面 58 名直读清单内（SA_ABS32_K、SA_CS_FRAME、
  SA_CS_MIN_GAIN、SA_CS_PROMOTE、SA_DEAD、SA_DTLS_DEBUG、
  SA_EPI_STUB、SA_FRAME_SHRINK、SA_FRAME_SORT、
  SA_IMM32_ZX、SA_INLINE_MAX_ADDED/BODY/INNER_CALLS、
  SA_MAX_SOURCE_BYTES、SA_NARROW、SA_NOFRAME、
  SA_NO_CONSTPROP、SA_NO_REL8、SA_PATH、SA_PEEP、
  SA_PRO_STUB、SA_PUSH_IMM、SA_REGALLOC_PROMOTE、
  SA_REGALLOC_XZ、SA_REMAT、SA_RETARGET_FAR、
  SA_RSP_FRAME、SA_STD_PATH、SA_XCHG、SA_XMM15_ZERO、
  SA_ZERO_PAIR，读取点在其他 lib 文件）；58 名中 24 名
  不在显式名单内（含 SA_MEM2REG/SA_INDEX_FUSION/
  SA_COMDAT_HELPERS/SA_DCE 等），但 bin/main:750 起
  sa_env_tag 兜底把环境里全部 SA_*（除 SA_PATH/
  SA_STD_PATH）逐名带值进 cache key，故 SA_* 直读名
  无一漏 key；SLA_* 五名与 OCAMLRUNPARAM 不进 sa_env_tag，
  靠各自路径（defcache/epoch 校验/GC）区分，38c 上提
  不得把它们并入 SA_* 快照表。结论：38c 上提清单 =
  58 直读名 + 31 cache-only 名的读取点复核，编辑前
  须逐名确认读取文件，旧 15var 表继续作废。
- 结论：38c 变量面已逐名钉盘（58+31、default-on 两名
  形态、三档 opt-in、cache 兜底覆盖），唯一拦路仍是
  内存门；达 4GB 照清单 0→5 开建，38c 刀按本节名单。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 04:42 第五批 38a/38b 编辑面逐函数只读预检（2026-12-29 04:42 CST，muse104822，未构建）

- 远端现核（ls-remote，SSH id_ed25519 + known_hosts 现核）：
  xiaomao-sla=6d9a9d57（epoch70，第四批 docs-only checkpoint，
  本地同树 6969faf3）、bear-ocaml-asm=893034d 未动且仍为
  祖先（merge-base --is-ancestor 现核 YES），无待合并前置。
  MemAvailable 本轮约 441MB << 4GB 门：不本地构建、不跑
  编译器，只读预检。本批钉前两刀 38a/38b 的逐函数编辑面，
  补 03:00 节的行号级记录为语义级。
- 38a 面（lib/inline_asm.ml）：`recursive_funcs` :103-166
  三段——defined 建表 :105-108（has_body 才入表，cap
  64..8192 按 sigs 数钳制）；边构建 :109-122，逐 defined
  函数扫 func_range 内全部 insts，仅 `Call` 且目标在
  defined 内才 add edges/redges 双向（Call_indirect/
  Native/外部 Call 一律无边，即递归判定只认直调已定义
  函数）；Kosaraju :123-166，第一遍迭代 DFS 求 finish
  order（显式栈防深调用链爆 OCaml 栈），第二遍 redges
  逆序分量，单成员分量须自边才算 recursive、多成员全员
  入 recursive 表。唯一调用 prepare :192 填 plan.recursive
  字段（:68）；消费者仅 expand_function 内三处：
  caller_recursive :613、max_added 钳 128 :615、
  depth2_ok 关 :616、site_stack_recursive 拒绝 :1012-1015。
  外部引用 Inline_asm. 全仓 3 处不变（emit_asm :2812
  expand_function、:144336 prepare 且 SA_NO_INLINE
  未设/为 0 才建 plan、:145561 profile_line 只读打印）。
  38a 刀法约束：stamp/单遍化只许动 :109-122 边构建段，
  Kosaraju 与消费者语义不变；边集须与现实现逐边全等
  （含重复 Call 的重复边——add 不去重，第二遍 members
  判定靠 comp 表防重，改去重须先证 order/members 不变）。
- 38b 面（lib/emit_asm.ml）：pure_callees 建表 :144959、
  填表 :145010、传参 :145077，唯一消费者 callee_info
  :3084（cs_preserve_all 或 has_body 且 pure 才豁免
  caller-saved 保存，结果进 callee_cache 按 func 名缓存）。
  判定语义逐条钉盘：mode=Runtime 整表为空（:144960
  门）；candidate = has_body 且 fkind 为 Normal/Exported
  （:144965-144967，Test_func/Ffi_wrapper 等非 candidate
  直接 impure）；一遍扫 candidate 函数体，Call_indirect/
  Native 即 impure，Call 目标非 candidate 即 impure、
  是 candidate 只记 callers 反向边（:144969-144995）；
  随后 impure 沿 callers 反向 fixpoint 传播（:144996-
  145008，队列式）；candidate 且未 impure 者入 pure 表
  （:145009-145011）。注释口径 :144940 前「One O(insts)
  pass plus reverse fixpoint」与实现一致。
  38b 刀法约束：stamp 只加 callers 收集处、impure 守卫
  不动（03:00 节口径复核仍成立）；三处易踩点——
  candidate 定义含 fkind 白名单不得放宽、Runtime 空表
  不得改成照常建表、callers 边只记 candidate 目标
  （记全目标会改变传播集与 pure 集，.o md5 必变）。
- 结论：38a/38b 编辑面已逐函数钉盘（边构建段/消费者
  三处、candidate 白名单/Runtime 空表/反向传播），
  唯一拦路仍是内存门；达 4GB 照清单 0→5 开建，
  38a 先行、38b 次之，每刀 gate 双臂 md5+计时判读。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 05:00 第六批 38d/38e 编辑面逐函数只读预检（2026-12-29 05:00 CST，muse104844，未构建）

- 远端现核（ls-remote，SSH id_ed25519 + known_hosts 现核）：
  xiaomao-sla=0d952b91（epoch70，第五批 docs-only checkpoint，
  本地同树 528ad44e）、bear-ocaml-asm=893034d 未动，无待合并
  前置。MemAvailable 本轮约 440MB << 4GB 门：不本地构建、
  不跑编译器，只读预检。本批钉后两刀 38d/38e 的逐函数
  编辑面，补 03:00 节行号级记录为语义级；至此 38a–38e
  五刀编辑面全部逐函数钉盘。
- 38e 面（lib/emit_asm.ml）：`loop_bonus_at` 建表 :2935-2976
  三段——label_idx 建表 :2936-2941（`Hashtbl.replace`，
  重复 label 后者覆盖、末位胜出）；回边区间收集 :2942-2957，
  仅 Jmp/Br/Br_null 三种跳转且目标 label 位置 j<i 才记
  interval (j,i)（前跳、未定义 label 一律无区间）；diff
  数组扫深度 :2958-2976，深度 1 记 bonus 7、深度 ≥2 记 31、
  无区间整表为空数组 [||]（消费者以 length=0 判无环）。
  累加面：cur_bonus :3115-3117 逐 inst 取 bonus，use :3005
  与 bump_br :3011 把 cur_bonus 累进 info.loop_bonus，
  bump_def 不累（defs 无 bonus，注释 :2928-2934 口径：
  rank-only，raw score 仍管 candidacy 与 r15 第五 pin 门）。
  消费者共 7 处语义：alloc_st_selected 在环判定 :2987、
  names 截断排序 :2884、pin candidacy（score≥3 且
  loop_bonus≥7）:3334 与 rank（min bonus 64 + #m2r 32）
  :3342-3348、第五 pin 保留（loop_bonus≥14）:3416、
  slot-share score :3619、clear_outline 在环判定 :3772、
  alloc outline 在环判定 :4238。loop_bonus 全仓只落
  emit_asm.ml，外部零引用（本轮 grep 现核）。
  38e 刀法约束：单遍化只许动 :2935-2976 建表段，bonus
  值（7/31）、空表形态、消费者语义不变；重复 label 策略
  须编辑前二选一写死——现实现末位胜出，单遍边建边查
  天然是首位胜出（跳转在后位重复 label 之前已按首位
  记区间），两策略区间集可不同、.o md5 必变，不得
  默认单遍即等价；选断言 fail 须先证 subset8 与全量
  语料无重复 label，选回退两遍须保留 replace 语义。
- 38d 面（lib/emit_asm.ml :145034-145052）：comdat 布尔
  五重门——mode=Object、fkind≠Test_func、
  SA_COMDAT_HELPERS=1（opt-in，默认关）、
  SA_NO_COMDAT_HELPERS 未设（设任意值即关）、fname 前缀
  命中。pre 守卫 :145040-145042：`String.length n >
  String.length p` 严格长于 + String.sub 等值，即 fname
  恰等于前缀本身不命中；六个显式前缀 __sla_deepcopy_/
  __sla_vcopy_/__sla_release_/__sla_reldup_/__sla_move_/
  __sla_relelems_，外加兜底 pre "__sla_" 且
  SA_COMDAT_ALL_SLA≠0（=0 时只剩六显式前缀）。
  下游：comdat 真走 .pushsection ...comdat :145069-145071
  并在函数尾 .popsection :145096，fsec 与 comdat 互斥
  （not comdat 才判 SA_FUNCTION_SECTIONS）。
  38d 刀法约束：pre 改 starts_with 顺带刀必须保留严格
  长于守卫（String.starts_with 本身允许等长命中，
  直接替换会改变 fname=前缀时的 comdat 判定）；
  短路顺序不变——mode/fkind/env 门在前，pre 只在
  SA_COMDAT_HELPERS=1 时才执行，默认路径零成本；
  env 三名（SA_COMDAT_HELPERS/SA_NO_COMDAT_HELPERS/
  SA_COMDAT_ALL_SLA）形态与 38c 上提名单交叉，
  38c 快照不得改变 =1 opt-in / 未设关 / =0 关兜底
  三种判定。验证档：38c 三档 md5-only 含
  SA_COMDAT_HELPERS=1 一档即覆盖 38d，38d 不单独成刀、
  不单独 gate，md5 不等与 38c 一并回退。
- 结论：38d/38e 编辑面已逐函数钉盘（末位胜出重复
  label、7/31 bonus、七处消费者；严格长于前缀守卫、
  五重门、短路顺序），38a–38e 五刀语义面全部钉完，
  唯一拦路仍是内存门；达 4GB 照清单 0→5 开建，
  38e 编辑前先写死重复 label 策略二选一。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。

## 05:15 第七批 回滚表与清单交叉核对只读预检（2026-12-29 05:15 CST，muse104881，未构建）

- 远端现核（ls-remote，SSH id_ed25519 + known_hosts 现核）：
  xiaomao-sla=5d0f1c9e（epoch70，第六批 docs-only checkpoint，
  本地同树 091a32e0）、bear-ocaml-asm=893034d 未动，无待合并
  前置。MemAvailable 本轮约 461MB << 4GB 门：不本地构建、
  不跑编译器，只读预检。本批把 2026-12-27 回滚 md5 表
  （docs/cold38-rollback-md5-table-20261227.md +
  tools/cold38/rollback-md5-table.json）与本清单 0→5 执行序
  及第四至六批钉盘逐项交叉，消一处口径差。
- 机读表自检本轮实跑：`python3
  tools/cold38/check_rollback_md5_table.py --repo-root .`
  输出 PASS（5 cuts、subset8=8、probes 12、repo-root
  checked），exit 0。探针盘上现核 12/12 存在：38a 4
  （dup_self/mutual_dup/dag_dup/cycle3_dup，cold38a-work）、
  38b 5（同四 + dup_wide，cold38be-work）、38e 3
  （loop_back/loop_nested/fwd_only，cold38be-work）；
  38c/38d 无探针、以 env 档 subset 为门，与表一致。
  subset8 八单元名与第三批钉盘一致（push_crypto、
  ai_tool_stream、server_sse、session_asset、system_prompt、
  turn、tool_patch、worktree_wire），md5 预期为同轮
  baseline 臂实测值、r1/r6/r12 共 24 次比较全等，
  不是预先算死的常数——基线重采（清单步 2-3）前无
  任何可比对的预期 md5，不许拿 cold37 旧值判读。
- env 档覆盖交叉：回滚表 38c 三档（default /
  SA_SLOT_SHARE=1 / SA_NO_REGALLOC=1）+ 38d 一档
  （SA_COMDAT_HELPERS=1），与清单步 5「38c 另加三档
  md5-only」合看为 default 计时档 + 三个 md5-only 档，
  覆盖等价、无漏档；第四批 58 getenv 名单中三档所涉
  SA_SLOT_SHARE/SA_NO_REGALLOC/SA_COMDAT_HELPERS 均在
  opt-in =Some 1 档，形态与回滚表档名一致。
- 口径差一处，本批裁定：第六批写「38d 不单独 gate，
  md5 不等与 38c 一并回退」，回滚表写 38d「须可独立于
  38c 剥离、不可独立剥离即回退触发」。裁定取严者：
  38d diff 必须可独立剥离（单独 revert 不碰 38c 上提
  面）；SA_COMDAT_HELPERS=1 档 md5 不等时先剥 38d
  复跑该档，复跑全等则只回退 38d、38c 保留，仍不等
  才整刀 38c+38d 回退。理由：38d 默认档收益≈0，
  连坐回退 38c 会丢已过三档的 getenv 上提；剥离复跑
  成本一档 subset，远低于重做 38c。编辑 38c 时
  comdat 前缀比较保持独立小 diff、单独 commit，
  不与上提面交织，否则按不可剥离处理、38d 不许随刀。
- 中性计时口径交叉一致：38a/38b/38c 中位 ±1% 内保留
  记中性、>baseline+1% 整刀回退不重试同形态；38e
  中性即回退（语义论证最重、无收益不担风险），与
  第六批重复 label 二选一前置叠加——38e 开编辑须
  同时满足策略写死 + 预期收益论证，缺一不编辑。
  计时口径仍为 htch-runtime 本地 jobs1 SA_TIMING
  emit_asm 中位，与 GHA 61.586s（jobs4）永不混比；
  subset 数字不外推冷编 ≤99s。
- 结论：回滚表、机读 json、清单执行序、第四至六批
  钉盘四面已交叉对齐，唯一口径差（38d 连坐 vs 可
  剥离）已裁定取严并写死归因序；达 4GB 照清单 0→5
  开建，38c 编辑时 38d 独立小 diff 单独 commit。
  bob 零改动、SA 未动、&mut 返回冻结、SAB 未动；
  本节 docs-only，epoch 不升。
