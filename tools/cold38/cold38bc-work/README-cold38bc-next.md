# cold38a 之后下一冷编面静态准备（2026-12-27 03:0x CST，muse98645，未构建）

小节：**cold38b pure_callees call 边去重 + cold38c getenv 上提**（38d 降级随 38c 顺带，
38e loop_bonus 单遍排最后）。基线 cold37 1cde4536（已入账）。本轮只文本现核+落盘+自检，
不编辑源码、不构建、不跑编译器。真实现带测试，MemAvailable>=4GB 后逐刀，推后报号。

## 内存大户核查（muse98645 第一件，2026-12-27 03:01 CST 本机 htch-runtime）
- MemTotal 8189768kB，MemAvailable 约430-470MB，**Balloon 6443824kB（约6.14GB）**——
  低可用是 hypervisor balloon 占走，不是进程吃掉。
- 进程 RSS 合计约329MB / 12 进程：hatch PID706 265MB（平台本体，勿动）、
  relay 监听 python3 PID1890 17MB（值守必需）、hatch-execd 11MB、systemd 6MB、
  watch_cold bash PID2343 2MB（守候必需）。无自有陈旧大户可清，清了也凑不出 4GB；
  内存回升只能等 balloon 回落，watch_cold 守候口径不变。

## 热点清单（现核 cold37-work/repo @1cde4536）
1. 38b `lib/emit_asm.ml:143398-143449` pure_callees：List.iter m.sigs 逐 caller 扫，
   Call 命中 candidate 即 `callers func := fsig.fname :: prev` 不去重，impure 传播
   靠 `Hashtbl.mem impure` 挡。改：stamp 表 func->last_caller 跳过重复 cons
   （草案 ../cold38ab-draft.md）。不变式：同名 sig 重复且间隔其他 caller 时只少
   去重、不改集合语义。估计 emit -0.5-2%（next-cuts 35b，待二分实测）。
2. 38c getenv 上提：emit_asm.ml 共 30 处 getenv_opt。已上提：模块级
   :613/:624-626/:1735-1736/:1935-1936、emit_asm 入口 per-module :143210-143249。
   仍 per-function 必读 3 处：:2736 SA_NO_REGALLOC、:2789 SA_PIN_CENSUS、
   :2976 SA_SLOT_SHARE；move_elide 门内 4 处 :2084/:2118/:2166/:2246（默认关短路）。
   仍 per-sig：:143382 CONST_COMDAT+REGALLOC、:143469-143470 COMDAT_HELPERS、
   :143485 COMDAT_ALL_SLA、:143495 FUNCTION_SECTIONS、:143507 RET_VOID。
   改：emit_asm 入口一次读齐，per-sig 直引，per-function 经模块 ref 传入
   （草案 ../cold38c-draft.md）。不变式：上提点在 emit_asm 入口非模块顶层，
   bin putenv 在 emit 前语义不变；进程内 emit 期间无人 putenv（编辑时复核 grep）。
3. 38d comdat 前缀 String.sub：默认 env 关时 pre 不执行，收益≈0，降级随 38c 顺带
   无分配比较，不单独成刀（../cold38de-draft.md）。
4. 38e loop_bonus_at 单遍 `lib/emit_asm.ml:2350-2395`：两遍全扫（建 label_idx +
   扫 jump 收回边区间）。label 唯一性新证据：`lib/referee.ml:1527 collect_setup`
   逐函数 lo..hi 内重复 label 即 `Trap.Duplicate_label` 陷阱（:1565-1569），
   经 Referee.verify（compile.ml:15）——凡经 verify 到 emit 的模块 label 必唯一，
   单遍等价成立；编辑时须复核 emit_asm 是否有绕过 verify 的直达调用点，
   有则 38e 保留两遍或加唯一性断言。排五刀最后、单独过门。

## 探针语料（probes/，复用 38a 四件，期望 pure 集静态标注）
- dag_dup.sa：leaf/mid/top 全 candidate 且只 call candidate → pure={leaf,mid,top}，
  main 是否 candidate 看 fkind；重复边 mid->leaf x3、top->mid/leaf 各 x2 是 38b 去重点。
- dup_self.sa / mutual_dup.sa / cycle3_dup.sa：递归环内全 candidate、只 call candidate
  → 环成员全 pure（impure 传播无源头），重复边去重不得改变 pure 集。
- 38c 无专用探针：以 subset8 八单元在默认 env 与 SA_SLOT_SHARE=1 /
  SA_NO_REGALLOC=1 两档 env 下双臂 .o md5 全等为门（开关值逐函数一致的直接证据）。
- 探针未跑编译器验证（同 38a 口径）；内存回升后先 baseline build-asm 跑通留 md5。

## md5 门落盘自检
- md5gate38bc.py（同 38a 门：相对路径逐个比，缺失/多出/不等/空集 exit1）
  sha256 d0c3307b…，`--self-test` 五例（等/差/多/缺/空）本轮实跑。
- subset8.txt sha256 42ebb1ee…，同 cold33-38a 八单元，自检核存在+大小。
- 38a 包同轮复检：run_subset38a.py --self-check PASS（8 单元在、4 探针边计数对、
  MD5GATE SELF-TEST PASS、MemAvailable 430008kB gate4GB=WAIT）。

## 内存回升即起跑顺序
38a（stamp 去重）-> 38b -> 38c(+38d 顺带) -> 38e（先复核 verify 直达性）；
每刀干净 worktree 编辑一刀 -> -j1 串行构建 -> 8 单元子集二分（emit_asm 段中位）
+ .o md5 门 8/8 + 探针双臂 md5；任一刀不等单独回退。批末 test_sla 全量 +
commit/push/readback，报 muse 入账。AO-AV 不碰；SLA 核心优先、demos 暂停；
epoch 输出字节不变则不升。
