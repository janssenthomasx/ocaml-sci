# SA → WebAssembly 后端（build-wasm）

状态：2026-12-26，分支 `xiaohuoche-sa-wasm`（叠 sunny-wasm）。
目标模型已裁定：**wasm32 线性内存**，不用 WasmGC / JS-string builtins；
设计思路借鉴 MoonBit 编译器（clean-room 重写，其 MPSL 许可证不允许移植源码）。

## 用法

```bash
sa build-wasm prog.sa -o prog.wasm   # 同时写 prog.wasm.glue.mjs
                                     # （fs 面另写同目录 sa-authfs.mjs 懒 chunk）
```

```js
import { instantiateSaWasm } from './prog.wasm.glue.mjs';
import fs from 'fs';
const api = await instantiateSaWasm(fs.readFileSync('prog.wasm'), host, grants);
const rc = api.instance.exports.main();
```

glue 做 marshalling + 默认 host（cluster 14）：capability grant 检查、
缺 host 响亮报错（不静默 stub）、host throw 包裹为 JS throw、
`readString(ptr,len)`（ptr+len UTF-8，重取 view）、BigInt `tagInt/untagInt`、
`makeClosure`、`arenaCheckpoint/arenaRestore`、`hostError()`。
调用方未供给的 extern 由默认 host 填（调用方优先，grant 检查在前；
`options.defaultHost:false` 关闭，`{fsRoot}` 限 fd_open 路径、
`{username}`、`{httpTimeoutMs}`）：npm os/path/util 形、EventEmitter/
hash（真 SHA-256）/userInfo JS 句柄表、JS callback 队列纯 JS 可跑浏览器；
fd/sa_fd/mmap 与 sa_fs_* 核心面 Node 下走真 fs、浏览器走 localStorage
虚拟 FS（cluster 25，见下节；两者皆无实例化响亮拒绝）；
http client 同步 send Node 下走 curl 子进程、浏览器走 seeded 预取队列
（无 seed 返回错误码 2、`hostError()` 说明），异步面走真 fetch；
signal/dlopen 家族/sqlite3 三件套
为合成句柄表（cluster 15，镜像 interp 桩：不投递 OS 信号、不加载原生库、
不碰数据库文件）；http server accept 不能同步阻塞，默认 host 伺服调用方
seed 的请求队列 `options.httpServerRequests=[{path,headers,body}]`、
响应经 `api.httpServerResponses()` 取回（不开 socket；无 seed 实例化
响亮拒绝，队列空 accept 响亮 throw）。`fd_read(fd)` ABI 无缓冲区：
读 4096 scratch 返回计数（interp 桩恒返 3，181 demo 因此与 interp 差一形）。
mmap(fd,len) 为快照形（pread 入线性内存，非活映射）。

## 网页版 host（cluster 25）

同一 .wasm + glue 直接放网页：`instantiateSaWasm(bytes, host, grants, options)`，
grant 检查在前（未授予 cap_fs/cap_net 响亮 throw，不填面）。

### 文件读写：localStorage 虚拟 FS

浏览器无 node:fs 时 fd/sa_fd/sa_fs 面自动落 localStorage（也可
`{webHost:true}` 强制、`{localStorage:shim}` 注入任意同步 Storage 形，
Node 探针即此形）。同步 Storage 与同步 extern 面天然对齐，无需改 SA 代码。

- 面：`fd_open/read/write/close`、`sa_fd_read/write/close`（1/2 走
  `options.onStdout` 或 console，未知 raw fd 响亮 -1）、`mmap/munmap` 快照形、
  `sa_fs_file_open/create/close/read/read_exact/write/write_all/flush/sync/
  sync_data/truncate/seek`（flags 位 read1/write2/create4/trunc8/append16，
  同 interp）、`sa_fs_read_file/read_to_string/write_file`（+base64 形、
  read_buffer 三件套）、`sa_fs_read_dir_json`（+dir_buffer 三件套）、
  `remove_file/rename/make_dir/create_dir/mkdir_p/remove_dir/remove_dir_all/
  remove_path/copy_file`、`sa_fs_metadata/metadata_json/len/is_file/
  is_directory/free`。错误码同 interp fs_err_code（ENOENT 3、EACCES 4、
  EINVAL 1、EBADF 2、其余 6）。watch 已填（cluster 54/55）；chown/link 面未填，缺面响亮；symlink 模拟层已填（cluster 55），授权面响亮拒。
- 键前缀隔离：`sa-fs:<fsRoot>|<规范化路径>`（`{fsPrefix}` 可覆写），
  值 `f:`+base64 文件 / `d:` 目录标记；`..` 越根拒绝（4），`/dev/null` 空文件。
  同源同 fsRoot 跨实例/跨会话持久；不同 fsRoot 互不可见。
- 配额：localStorage 约 5MB/源（base64 膨胀 4/3）。超限响亮错误 6 +
  `hostError()` 说明、旧值不变、不静默截断；`{fsQuotaBytes}` 可预检
  （探针/自限形）。`{webFsFiles:{path:string|Uint8Array}}` seed 缺失文件
  （不覆盖已持久值）；`api.webFsFiles()` 快照回 `{path:Uint8Array}` 供下载/导出。
- Node 侧同一组面走真 fs（`{fsRoot}` 限路径），同一 SA 程序两边同形。

### 真用面：用户授权本地文件（cluster 26）

口径（用户直令 2026-12-26）：**测试用模拟的，真正用时用用户授权的。**
模拟 localStorage FS 是测试/默认面；真用走 File System Access API，
用户在系统选择器里授权后网页才拿到本地文件/目录句柄：

- `api.fsAuthorizeFile({path?})` → `showOpenFilePicker`（须用户手势），
  请求 readwrite 权限，文件预载进**内存 overlay**（`path` 缺省用文件名），
  SA 同步面照常跑；返回 `{path,size,persisted}`。
- `api.fsAuthorizeDirectory({path?})` → `showDirectoryPicker`，
  递归预载整棵目录（相对路径入 overlay），返回
  `{name,files,skipped,totalBytes}`。
- `api.fsFlushAuthorized(path?|{path,force,confirmDeletes})`：
  dirty 文件经 `createWritable` 写回（见下硬化条）；无句柄/权限拒绝
  响亮 throw，不静默丢写。
- 句柄存 IndexedDB（库 `sa-fs-handles`，键同 fsPrefix 前缀）；
  `api.fsRestoreAuthorized({requestPermission})` 下次会话恢复：
  权限已 granted 直接预载，prompt 态默认跳过并报 `skipped`
  （浏览器要求手势内重确认，传 `requestPermission:true` 时请求）。
- 支持面：Chromium 系（Chrome/Edge）；Safari/Firefox 无
  showOpenFilePicker 时响亮 throw，不回退模拟冒充真文件。
  `options.picker`/`options.indexedDB` 可注入（headless 探针形，
  真选择器无法在 headless 弹出，探针以句柄注入验证并披露）。

硬化（cluster 27，komodo 98163 / lion 98172 评审落地）：

- **授权内容 memory-only**：真文件内容只驻内存 overlay，**不落
  localStorage**（localStorage 只留模拟/测试数据；授权路径上的旧
  残留会被清掉，`api.webFsFiles()` 快照也不含授权内容）。IndexedDB
  只存句柄不存内容副本；跨会话恢复只恢复句柄并重走权限确认。
  `api.fsRevokeAuthorized(path?)` / `api.fsClearAuthorized()`：
  句柄、overlay 副本、IndexedDB 条目三样一起清（宿主 UI 触发）。
- **目录预载上限 + 排除**：默认单文件 8MiB、总字节 32MiB、文件数
  1000（`{maxFileBytes,maxTotalBytes,maxFiles}` 或实例化
  `fsMax*` 覆写）；默认排除 `.git`/`node_modules`/`_build`/`target`/
  `dist`/`.next`/`__pycache__`/`.cache`（按名任意深度匹配，
  cluster 41；`{excludeNames}` 覆写、
  `{includeExcluded:true}` 关闭）。先扫描计数再预载：文件数/总字节
  超限响亮拒绝且什么都不预载；排除项与单文件超限项列入返回的
  `skipped`（不静默截断）。`{confirmPreload(info)}` 可在预载前
  看计数/总大小并取消。整树预载只适合小目录；项目树二档终局是
  分块懒读/OPFS Worker 同步句柄，未落地，不冒充能吞整个项目。
- **flush dirty-only + 冲突检测**：只写预载后改过的文件（与预载
  快照逐字节比对），干净文件列入 `result.skippedClean`。写回前比对
  预载时记录的 size/lastModified：外部已改且本地也改 → 响亮 throw
  列冲突（`error.conflicts`）、什么都不写，宿主决定后
  `{force:true}` 才覆盖；本地干净但外部已改列入
  `result.externalChanges` 不动它。授权目录下新建文件 flush 时真
  创建（`result.created`）；删除默认只报 `result.pendingDeletes`，
  `{confirmDeletes:true}` 才经父目录句柄真删；改名 = 新路径创建 +
  旧路径待删。目录建/删经父句柄传播（cluster 38，见下条）。
  `createWritable` 是截断写非原子写，中途崩溃可能留半截文件
  （File System Access 无 temp+rename 面，披露不假装）。
- **flush 时机**：程序退出时、宿主显式调用、长会话周期检查点；
  崩溃/关页面未 flush 的改动会丢（`beforeunload` 只能启动不能
  await flush，尽力而为示例）：
  `addEventListener('beforeunload', () => { api.fsFlushAuthorized(); })`。

### OCaml 运行时 host 面 + 负偏移（cluster 27）

komodo 98133 试编三卡点后端两项落地（第三项 GC 虚拟预留缩减归
前端 wasm profile）：

- **负偏移 load/store**：`hdr = load v-8`（OCaml 块头在 ptr-8）折进
  checked base——base 仍须是真零扩展 i32 ptr（伪造 base 即使有效
  地址落界内也 trap），有效地址 `base+offset` 须在 `[0,2^32)` 否则
  trap，不 wrap 别名。界内正偏移保持 memarg 形，代码体积不变。
  atomic/cmpxchg/rmw 同路。
- **默认 host OCaml extern 集**（镜像 interp 形状，调用方供给优先）：
  `sa_io_stdin/stdout/stderr/write/write_all/read`（句柄 1/2/3，
  stdout 走 `options.onStdout`/process/console，stdin 走
  `options.stdin` 或 Node fd0）、`sys_exit`/`sa_sys_exit`/`exit`/
  `abort`（记 `api.exitCode()` 后 throw，JS 无法 unwind wasm 栈）、
  `sys_argc`/`sys_argv`/`sa_env_argc`/`sa_env_args_json`
  （`options.argv`）、`sa_env_get/has/set_var/remove_var` +
  `sa_env_buffer_len/data/free`（descriptor `[len][pad][bytes]`，
  `options.env` 缺省 process.env）、`sa_modstate_get_u64/set_u64/slot`
  （64 槽上限同 interp）、`memset/memmove/memcpy/memcmp/strlen`、
  `mprotect`（披露的 no-op 0：wasm 线性内存恒 RW，PROT_NONE 预留
  不强制）、`time`/`sa_time_unix_s/ms/ns`/`sa_time_instant_ns`/
  `sa_time_cpu_ns`、`getpid`、`signal`（合成句柄表）。env/argv/exit/
  modstate/time/mprotect/signal 归 `cap_host`，grant 须含之。
- **mmap**：canonical 6 参形是内建运行时面，签名不符形落默认 host
  同语义：匿名（fd=-1、addr=0）零填充 bump 分配；固定地址/文件
  映射/单次 >512MiB 返 `MAP_FAILED(-1)` 不说谎成功也不 trap
  （GC 大预留由前端 profile 缩，host 不伪造）。demo 形 `mmap(fd,len)`
  快照形不变。
- hello 探针（负偏移块头 + 上述 extern 集）在 Node 无 host 供给
  跑通，入 test_wasm（`ocaml hello default host node`）。

### GC 预留 profile + 大程序编译缩放（cluster 28）

- **预留是已提交内存**：wasm 线性内存无 PROT_NONE 虚拟预留，
  `mmap` 匿名形成功即 bump + `memory.grow` 真占页（64MiB 预留
  实测 pages 1→1025）。前端 wasm profile 必须把 OCaml GC 预留
  缩到预算内，host 不伪造未提交基址。
- **profile 口径**：emit 期 `SA_WASM_GC_RESERVE_MIB=<1..960>`
  （默认 512）封顶内建运行时单次匿名 mmap；签名不符落默认
  host 的形由 glue `options.gcReserveMiB` 同口径封顶。
  超限返 `MAP_FAILED(-1)`；非法 env 值 build 响亮报错。
  `api.memoryPages()` / `api.gcReserveMiB()` 可读回。
- **munmap 复用 + errno（cluster 29，lion 98299 探针）**：wasm
  memory 不能 shrink，`munmap(addr,len>=16)` 入运行时 free list，
  后续同尺寸/更小匿名 `mmap` first-fit 复用并清零（64MiB
  mmap→munmap→mmap 同基址、pages 不涨，入 test_wasm）；不复用
  的释放不回 OS，峰值页数只涨不落，披露。失败 errno 经
  `sa_wasm_last_errno()` 读：超 profile 上限 `ENOMEM(12)`；
  固定地址/`MAP_FIXED`/文件映射/零长/坏 munmap `EINVAL(22)`，
  一律 `MAP_FAILED(-1)` 响亮不静默近似。`PROT_NONE(prot=0)`
  仍是已提交零填充页（不强制不可访问，同 mprotect no-op 披露）。
  默认 512 是**单次上限非立即提交**，不 mmap 不占页；ococ
  轻量口径建议 profile 显式调小（如 64/128）。
- **caps 只影响性能（cluster 29）**：coalesce 槽上限/inline
  body 上限在默认、极小（=1）、极大（=100000）三档下对
  >128 活跃槽 + 互递归（SCC dedup 不误合并）程序结果逐字
  相同（20401），入 test_wasm。glue 实际字节随程序面浮动
  （hello 形 8106B，e2e 形约 60KB 含全 default host），slim
  阈值 6400 只约束最小 hello 形，不追体积跑。
- **网页端到端（cluster 29）**：模拟 FS 写读 + 授权文件预载/
  dirty flush 写回（授权内容不入 localStorage）+ seeded
  fetch 同步命中 + mmap 复用，一程序 Chrome 159 真机
  main=42、跨实例持久 main2=42（headless 句柄/IDB 注入披露）。
- **lion 98333 七项（cluster 30）**：
  1. `PROT_NONE` **保护不强制**：prot=0 的映射已提交零填充且
     可读写不 fault，guard page 不护；`mprotect` no-op 同。
     与 POSIX 语义分歧明示，探针入 test_wasm（写后读回）。
  2. 部分 `munmap` 已支持：子区间释放、余块 split（16 对齐，
     余 >=16 回 free list）、相邻块 coalesce（含桥接两块）、
     跨相邻映射整段释放；与已有 free 块重叠/重复 munmap
     `EINVAL` 响亮。first-fit 扫描 O(free 块数)，无压缩，
     长期碎片靠 coalesce 缓解不消除，披露。len<16 不入
     free list（成功但不复用）。
  3. 清零在**复用时**不在 munmap 时（munmap 只写 16B 链表头，
     旧字节仍在，探针证）；复用 memset 触页，RSS 口径带
     **峰值已提交页**（`api.memoryPages()`），不只 cap：
     memory 不能 shrink，峰值只涨不落。
  4. `sa_wasm_last_errno` 全局单槽（单线程模型）：成功调用
     **不清除** errno（POSIX 保留语义，探针证）；嵌套失败
     覆盖、嵌套成功不覆盖；初值 0。
  5. caps 钳制护栏：coalesce 槽 <=1024、inline body <=4096、
     multi max/sites/growth <=256/64/4096，荒谬 env 值
     （100000000 探针）钳后语义同、编译成本有界。
  6. 真实 fetch：同源真 fetch Chrome 159 真机 200、跨源/
     连接拒绝响亮 reject（Node + Chrome 探针）；seeded 同步
     命中仍是模拟语义。授权 flush 写失败响亮 reject 且
     dirty 保留可重试（探针证）；真实文件选择手势流程
     headless 未证（句柄/IDB 注入披露在案）。
  7. slim e2e 实际字节（cluster 29 e2e 形，face-filtered
     glue）：wasm 2610B + glue **60497B** = 63107B；ococ
     profile 用 slim 时以此数预算，不是最小形阈值 6400。
     （cluster 31 后更新见下条。）
- **glue 段级瘦身（cluster 31）**：default host 前导段
  （状态表/辅助/web-fs/授权 FS/http/ws/OCaml 运行时段）
  按段可达性剔除——段仅当从保留 entry 或门控 ctx api 根
  （授权 FS 根仅 fd/sa_fd/sa_fs 面、httpSendAsync/
  prefetchHttp 仅 http client/fetch 面、websocketSent
  仅 websocket 面、httpServerResponses 仅 server 面）
  可达时才 emit；生成 glue 剥离注释行（模板与本文保留
  说明）；api 面方法仅当模块导入对应面时存在（无面 =
  无方法，cluster 16 先例），capability 授予检查与
  缺面响亮 throw 不变。实测同 e2e 形：wasm 2610B +
  glue **38932B**（60497→38932，-35.6%）= 41542B，
  模拟 FS/授权 FS/fetch 面保留，ws/SSE/OCaml 运行时/
  fd openEntry 等死段消失；fetch-only/fs-only/mmap-only
  段探针入 test_wasm（mmap 为内建运行时面，glue 5393B
  无 default host）。残余：授权 FS 段本身约 19KB 是
  fs 面模块的地板（cluster 32 拆懒加载，见下条）；
  PROT_NONE 非强制、errno 全局单槽、碎片无压缩、
  真实文件选择手势 headless 未证（cluster 30 披露延续）。
- **授权 FS 懒加载分包（cluster 32）**：picker/IndexedDB/
  flush/restore/revoke 段移出主 glue，emit 为同目录
  `sa-authfs.mjs` chunk（`installAuthFs(env)`），主 glue
  仅留 stub，首次 `fsAuthorize*/fsFlush*/fsRestore*/
  fsRevoke*/fsClear*` 调用时动态 `import()`（默认
  `./sa-authfs.mjs` 相对 glue，`options.authFsModuleUrl`
  可覆盖；build-wasm 自动把 chunk 写在 glue 同目录，
  部署须一并带上）。内存 overlay 与同步面留在主 glue，
  模拟 FS/fetch 与已授权同步读写不等待 chunk；chunk
  加载失败响亮 throw（指明部署/覆盖口径）且可重试，
  不静默回退模拟冒充真文件。实测同 e2e 形：wasm
  2610B + 主 glue **23374B**（38932→23374，-39.9%）
  + 懒 chunk 17348B（仅真用授权时加载；部署总字节
  40722B，stub/header +1790B 披露）。
- **懒 chunk 加载语义（cluster 33，lion 待证）**：并发
  首次授权面调用共享同一次 import+install（in-flight
  promise 在任何用户代码——opts getter/import/install——
  运行前即存槽）；import 或 install 任一失败都不缓存
  （identity-guarded 清槽后 reject），条件恢复后下一次
  调用真重试（install 失败重试时模块走 import 缓存、
  install 重跑）；成功才缓存。计数探针 chunk 入
  test_wasm（并发 6 面 imp=1/inst=1、import 失败后
  写回 chunk 重试成功、install 首抛后重试成功）。
  实测同 e2e 形主 glue 23374→**23532B**（+158B）。
- **懒 chunk 残余两项 + OPFS 大文件层（cluster 34，
  muse 98592）**：① `options.authFsModuleUrl` getter
  抛错与 import/install 失败同口径——响亮 reject、
  不缓存、条件恢复后真重试（计数探针 gets=2/imp=1/
  inst=1）；② install 部分副作用（先覆写部分 ctx 面
  再抛）失败时面覆写回滚到 stub wrapper，无半装面
  可调用，重试 install 幂等重跑（探针 PARTIAL 不泄漏、
  inst=2 成功）。③ OPFS：模拟 localStorage 约
  5MB/源、授权面需手势，OPFS
  （`navigator.storage.getDirectory`）源私有、配额
  GB 级、无手势。`api.fsOpfsLoad({path?,subdir?,
  createSubdir?,caps?,confirmPreload?})` 预载进同一
  内存 overlay（不入 localStorage），同步面不变；
  `api.fsOpfsFlush({force?,confirmDeletes?})` 走同一
  dirty-only/冲突/删除语义但作用域限 OPFS（不写授权
  文件），新建文件落 OPFS；`api.fsStorageEstimate(
  {persist?})` 回 `{usage,quota,persisted}`。caps
  默认 64MiB/文件、256MiB 总、1000 文件（overlay
  内存 bound，披露），超限响亮零预载、skipped 列明，
  排除表同授权目录。OPFS 面同在懒 chunk
  `sa-authfs.mjs`；revoke/clear 只清 overlay，OPFS
  内容留盘、下次 load 回来。实测同 e2e 形主 glue
  23532→**24729B**、chunk 22430B（仅真用授权/OPFS
  时加载）；Chrome 159 真 OPFS 预载→main=42→flush
  写回 hello-web、localStorage 键 0、quota>0。
- **网页自动 flush（cluster 35）**：dirty 授权/OPFS 数据
  只在内存 overlay，关页/隐藏不 flush 即丢。
  `await api.fsInstallAutoFlush({target?,document?,
  onError?,authorized?,opfs?,force?,confirmDeletes?})`
  装 `pagehide` + `visibilitychange`(hidden) 监听，
  触发时 flush 授权+OPFS 两作用域（dirty-only/冲突/
  删除语义不变，未加载作用域跳过不报错）；并发触发
  合并为一次 in-flight，flush 中再触发只排一轮。
  返回 `{flushNow,stats,uninstall}`；事件路径错误走
  `onError`（缺省 console.error + lastError），
  `flushNow()` 响亮 reject。pagehide 异步 flush 是
  best-effort（浏览器可能先杀页），不冒充持久保证。
  面在懒 chunk；实测同 e2e 形主 glue 24729→**25042B**、
  chunk 22430→25349B；Chrome 159 真 OPFS 预载→
  main=42→派发 pagehide→写回 hello-web、triggers=1。
- **定时 flush + dirty 摘要 + 关页警告（cluster 36）**：
  `fsInstallAutoFlush` 增 `intervalMs` 定时 flush（崩溃/
  杀页损失界定在一个间隔内；timer 可注入
  `options.setInterval/clearInterval`，宿主支持时 unref
  不阻 Node 退出，非法值响亮 throw，uninstall 清 timer，
  `stats().intervalTicks` 计数，定时触发同计 triggers）；
  返回句柄增 `dirty()` 同步摘要（授权/OPFS 两作用域
  dirty/created/pendingDeletes 路径表 + total，无 IO，
  与 flush 同 dirty 判定）；`warnOnUnload:true` 装
  `beforeunload` 守卫，dirty 非空才 preventDefault 请
  浏览器确认离开，干净永不警告。实测同 e2e 形主 glue
  **25042B 不变**、chunk 25349→**27883B**；Chrome 159
  真机 intervalMs=200 定时写回 hello-web、dirty
  total 1→0、beforeunload dirty 时 prevented=1 干净
  prevented2=0、lsKeys=0。
- **外部变更检查 + 重载（cluster 37）**：flush 冲突此前
  只有 force 覆盖或重新授权/恢复（重新预载会静默丢
  本地 dirty 编辑）。`api.fsCheckExternal(path?|{path,
  opfsOnly})` 只读扫描授权/OPFS 句柄（size/mtime 对
  base 快照，与 flush 同判定），回 `{checked,conflicts
  (dirty+外部),externalChanges(干净+外部),missing,
  pendingDeletes,dirty}`，不写不改 overlay；
  `api.fsReloadExternal(...)` 把外部版载入 overlay+base：
  干净文件自由重载，dirty/待删文件拒绝（列明、本地版
  保留）除非显式 `{discardDirty:true}`；外部缺失只
  列明永不删 overlay；超 cap 候选在重载前响亮拒绝
  （`maxFileBytes`，OPFS 缺省 64MiB）。flush 冲突错误
  文案指向两面。面在懒 chunk；实测同 e2e 形主 glue
  25042→**25625B**、chunk 27883→**32369B**、wasm
  2610B；Chrome 159 真 OPFS 外部改写→conflicts=1→
  reload refused=1→discardDirty reloaded=1→干净、
  lsKeys=0。
- **目录建/删父句柄传播（cluster 38）**：预载目录记入
  base 集；本地 `mkdir`/`mkdir_p` 新目录 flush 时浅到深经
  父句柄 `getDirectoryHandle(name,{create:true})` 真建
  （`result.createdDirs`，在新建文件之前）；预载目录
  `rmdir`/`remove_dir_all` 是待删（并入
  `result.pendingDeletes`，另列 `result.pendingDeleteDirs`），
  `{confirmDeletes:true}` 时文件删完后深到浅非递归
  `removeEntry`（`result.deletedDirs`），外部文件残留使
  删除响亮失败、目录保持待删。建后未 flush 又删的目录
  磁盘上从未存在，墓碑直接丢弃不报。`dirty()` 摘要增
  `createdDirs`/`pendingDeleteDirs` 并计入 total。授权与
  OPFS 两作用域同口径（`fsOpfsFlush` 限 OPFS 根）。
  面在懒 chunk；实测同 e2e 形主 glue 25625→**25683B**、
  chunk 32369→**35099B**、wasm 2610B；Chrome 159 真
  OPFS mkdir_p new/deep + 写 f.txt + rmdir old→flush
  createdDirs=new|new/deep、deep=deep、old 待删保留→
  confirm 后 old 真删、lsKeys=0。
- **外部新增发现 + 创建冲突防护（cluster 39）**：外部在
  授权/OPFS 根下新增的文件/目录此前不可见（check/reload
  只认预载句柄），且本地新建文件 flush 到外部同名新增
  路径会经 `getFileHandle(create)`+截断静默覆盖。
  `fsCheckExternal` 现亦遍历根（排除表同预载，
  `{maxScanEntries}` 默认 10000 界定遍历，超界响亮拒绝
  不做部分扫描）：未知外部文件/目录列
  `addedExternal`/`addedExternalDirs`，与本地新建/墓碑/
  模拟条目碰撞者并入 `conflicts`（reason
  `external-added`）；`fsReloadExternal` 把干净新增载入
  overlay+base（目录浅到深，`reloaded[].added`、
  `result.addedDirs`），碰撞拒绝除非
  `{discardDirty:true}`，超 cap 仍先响亮拒绝零载入。
  flush 写前预检新建路径父句柄：外部同名文件是冲突
  （什么都不写，含 dirty 文件）除非 `{force:true}`；
  类型不符（外部目录 vs 本地文件、外部文件 vs 本地
  目录、父段被文件挡）force 亦冲突。面在懒 chunk；
  实测同 e2e 形主 glue **25683B 不变**、chunk
  35099→**41699B**、wasm 2610B；Chrome 159 真 OPFS
  外部新增 collide/fresh/freshdir→check
  added=collide|fresh conflicts=1→reload fresh、
  collide 拒绝→flush 冲突 external 原样→force 覆盖
  local、lsKeys=0。残余：排除表内新增（.git 等）不
  发现（同预载口径）；扫描成本随根大小线性，界外
  响亮拒绝须显式抬界或扫子目录；单文件授权无根可
  遍历，新增发现只对目录/OPFS 根。
- **lion 四点修复（cluster 40）**：① TOCTOU 收窄——
  flush 新建文件/目录在 create 前紧邻复检外部同名，
  建后写前查 size（预存非空即响亮中止、外部字节
  不动，错误带 `conflicts` 与已 flush 部分）；残余
  窗口是最后一瞬新建的外部空文件，与真新建不可
  区分，明写。② 排除表条目不计 `maxScanEntries`
  也不下钻（大 `.git` 不吃扫描界）。③ 碰撞判定
  折叠键（NFC + 小写）：大小写/Unicode 规范化
  碰撞列 `external-added-folded`（带 `foldedWith`），
  flush force 亦冲突、reload `discardDirty` 亦拒绝
  （载入会成歧义折叠对，须改名一侧）；非完整
  Unicode case folding（ß/İ 等仍 distinct）。
  ④ 父拒子拒：被拒新增目录的子文件/子目录列
  `external-added-parent-refused` 不载入；墓碑/文件
  挡住的祖先下新增列 `external-added-parent-deleted`
  /`-parent-file`，discard 亦拒绝（父目录同批
  discard 载入复活时子文件放行）；墓碑删除后
  flush 前重建标 `resurrected`（`dirty()` 摘要
  `resurrected` 表、flush 结果 `result.resurrected`
  与条目 `resurrected:true`，干净复活亦报，total
  仍只计待办动作）；reload 新增目录入 base 集
  探针锁定（其后 rmdir 为待删）。面在懒 chunk；
  实测同 e2e37 形 wasm 2610B 不变、主 glue
  25683→**25923B**、chunk 41699→**49864B**；
  Chrome 159 真 OPFS main=42 scanned=4（.git 20
  文件不计数）conflicts=box/inner:external-added|
  collide:external-added-folded→reload 父拒子拒→
  discard 载入 box/inner→force flush 折叠冲突
  external 原样、Collide 未建、lsKeys=0。
- **lion 补探针四项（cluster 41）**：① 中止时已 flush
  部分状态锁定：已写文件 base 已更新（`dirty()` 不再
  报 dirty）、已建目录入 base 集、已建文件入句柄集；
  中止错误带 `error.flushed`/`error.created`/
  `error.createdDirs`/`error.resurrected` 部分结果；
  移除冲突后重试只写剩余项收敛，不重复冲突、不重写
  已 flush 部分。新建文件条目带
  `emptyAdoptionPossible:true`（写前 size=0，最后一瞬
  外部空文件接管与真新建不可区分，归属不明示不冒充）。
  ② 排除匹配**按条目名、任意深度**：嵌套
  `sub/.git`/`sub/node_modules` 同样排除（预载/OPFS/
  外部扫描同口径），`{excludeNames}` 换名集、
  `{includeExcluded:true}` 关闭；扫描结果新增
  `excluded` 计数（不计 `scanned`/`maxScanEntries`，
  但排除条目本身仍占父目录一层遍历步，数量无界时
  父层成本线性，残余明写）。③ 本地-本地折叠对
  （同时新建 `Collide.txt`+`collide.txt`）flush 预检
  `local-folded-duplicate` 什么都不写，删一侧后重试
  收敛；本地墓碑与外部折叠新增分类
  `external-added-folded`（`foldedWith` 墓碑路径），
  且 `{confirmDeletes:true}` 删除预检新增
  `delete-folded-sibling` 冲突（force 亦不越）——
  大小写不敏感卷上 `removeEntry(精确名)` 可能误删
  折叠文件，须先改名/移除折叠兄弟再重试。④
  `resurrected` 消费方契约：墓碑删除后 flush 前重建
  的路径出现在三处——`dirty().authorized/opfs.
  resurrected`（字符串数组，flush 前）、flush 结果
  `result.resurrected`（字符串数组，含干净复活）与
  对应条目 `resurrected:true`；它只报「曾删又建」
  事实、不计入 `dirty().total` 待办数，flush 后
  清空；消费方据此提示用户而非当普通 dirty 处理。
  面在懒 chunk；实测同 e2e37 形 wasm 2610B、主 glue
  **25923B 不变**、chunk 49864→**51185B**；test_wasm
  **219/219**（215 不退化 +4）；Chrome 159 真 OPFS
  main=42 nested skipped=sub/node_modules|sub/.git
  scanned=5 excluded=2 conflicts=collide:
  external-added-folded|Collide flushErr=
  delete-folded-sibling|collide both=true→移除后
  deleted=Collide lsKeys=0。
- **lion/komodo 探针四项（cluster 42）**：①
  `emptyAdoptionPossible` 生命周期：标记跨同 flush
  后续中止保留，`dirty()` 每作用域
  `emptyAdoptionPossible` 表可见，下一次**成功**
  flush 结果 `result.emptyAdoptionPossible`（数组）
  报告后清空——重试只见 skippedClean 也不丢归属
  警告；中止错误带 `error.emptyAdoptionPossible`。
  已建目录入 base 集，中止重试 `createdDirs` 只剩
  未建部分收敛。② 排除名折叠匹配（NFC+小写：
  `.GIT`/`Node_Modules` 同样排除，普通文件同名亦
  排除）；`{allowPaths:[...]}` 路径 allowlist
  （精确路径或目录前缀绕过排除，祖先目录仅为到达
  allowlist 路径而遍历、其内非 allowlist 兄弟仍
  排除，allowlist 目录本身整棵纳入）；枚举上限：
  预载 `skipped` 默认上限 1000
  （`{maxSkippedPaths}`，溢出计 `skippedTruncated`），
  外部扫描回传 `excludedPaths` 路径清单默认上限
  100（`{maxExcludedPaths}`，溢出计
  `excludedTruncated`，`excluded` 计数仍全量）。
  ③ 折叠对内容：`local-folded-duplicate` 冲突带
  `localSize`/`collidesSize`/`contentsDiffer`；
  覆盖范围扩到 dirty 预载文件之间（komodo 双
  dirty：两边都改不同内容零写冲突，不再后写静默
  覆盖先写）；删一侧前可用新面
  `api.fsOverlayFiles()` 快照 overlay 字节恢复被删
  侧（`webFsFiles` 仍不含 overlay，这是显式
  opt-in 副本）；双折叠兄弟**都**待删时
  `confirmDeletes` 不再误拦（精确名双删放行），
  只删一侧仍 `delete-folded-sibling` 守卫。④
  `resurrected` 中止保留：标记只在 flush 成功后
  清空，中止错误 `error.resurrected` 带全量在域
  标记，`dirty()`/重试结果不漏报；删-建循环
  Set 去重单条；`dirty()` 新增 `attentionPaths`/
  `attentionTotal`（全部表并集，含 resurrected 与
  emptyAdoptionPossible）——只看 `total` 的消费方
  在 total=0 时会漏报这两类标记，判干净须看
  attention。面在懒 chunk（fsOverlayFiles 在主
  glue）；实测同 e2e37 形 wasm 2610B 不变、主 glue
  25923→**26478B**、chunk 51185→**56138B**；
  test_wasm **223/223**（219 不退化 +4）；Chrome
  159 真 OPFS main=42 files=node_modules/keep.txt|
  keep.txt|collide.txt|Collide.txt（allowlist 载入）
  skipped=node_modules/other.txt skippedTruncated=1
  resurrected=keep.txt total=0 attention=1
  conflict=local-folded-duplicate:true
  snap=upper-content|lower
  deleted=collide.txt|Collide.txt bothGone=true
  excluded=3 excludedPaths=node_modules/other.txt
  excludedTruncated=2 lsKeys=0。
- **lion 五组探针（cluster 43）**：① 标记 stale/
  作用域清理：`resurrected`/`emptyAdoptionPossible`
  按 `opfsPaths` 分作用域（授权与 OPFS 根同为 `""`
  时不再误入 OPFS），overlay 已消失/墓碑化的标记
  在 `dirty()` 时剪除；本地删除 adopted 文件、外部
  重载（`discardDirty` 含）退役对应标记，不留 stale
  attention。② 截断计数契约：
  `skippedTruncated`/`excludedTruncated` 是**计数**
  （number，0=无省略）永不为布尔，布尔形为
  `hasSkippedTruncated`/`hasExcludedTruncated`；
  上限须非负整数（0=清单为空全计数，Infinity=
  无界），负数/小数/NaN 响亮拒绝；
  `confirmPreload` 与超限错误亦带
  `skippedTruncated`。③ `allowPaths` 折叠规范化：
  反斜杠、`.`/`..` 段、首尾斜杠规范化后按
  NFC+小写折叠匹配（allow `.git/config` 可达
  `.GIT/config`，大小写敏感卷上两拼写都在则都
  允许，披露）；越根/空条目响亮拒绝不静默丢弃；
  前缀匹配保留 `/` 边界（`node_modules` 不放行
  `node_modules2`）。④ 同内容折叠对仍零写冲突
  （`identicalContents:true`、`contentsDiffer:false`、
  `resolution:"delete-one-side"`——双写会造出守卫
  要防的歧义对）；`api.fsOverlayFiles(options)`
  有界快照：`{paths:[...]}` 只复制指定路径、
  `{includeDeleted:true}` 墓碑报 `null`、
  `{maxTotalBytes}` 超限响亮拒绝，副本改动不触
  overlay（api wrapper 透传 options，此前丢参已修）；
  `confirmDeletes` 逐项删前复检：折叠兄弟中途
  外部重建/外部改动中止并带 `error.deleted`/
  `error.pendingDeletes`/`error.alreadyMissing`
  可重试收敛，外部已删收敛为 `alreadyMissing`
  不再 NotFound 中止，`force` 只越外部改动复检
  不越折叠兄弟。⑤ `dirty({maxAttentionPaths})`：
  `attentionPaths` 为去重并集（一路径多类只计
  一次），上限截断清单、`attentionTruncated` 计
  省略数、`attentionTotal` 保持全量并集大小；
  每作用域表不截断；非法上限响亮拒绝。实测同
  e2e37 形 wasm 2610B 不变、主 glue
  26478→**27531B**、chunk 56138→**61085B**；
  test_wasm **228/228**（223 不退化 +5）；Chrome
  159 真 OPFS main=42 files=.GIT/config|Collide.txt|
  collide.txt|gone.txt|keep.txt|mod.txt|
  node_modules/keep.txt（折叠 allowlist 载入）
  skippedTruncated=1:number:true
  resurrected=keep.txt attention=3 capPaths=2
  capTruncated=1 identical=true:delete-one-side
  overlayKeys=Same.txt capErr=true
  deleted=collide.txt|Collide.txt
  alreadyMissing=gone.txt
  modAbort=delete-external-modified modDeleted=mod.txt
  excludedTruncated=2:true lsKeys=0。
- **跨标签页协调（cluster 44）**：两标签页同授权目录/
  OPFS 根各持私有 overlay，此前他页 flush 只以冲突
  形式被发现。`api.fsInstallCrossTab({id?,channel?|
  channelName?,BroadcastChannel?,locks?,lockName?,
  requireLock?,autoCheck?,onExternal?,onError?})`
  加入 BroadcastChannel（缺省 `sa-wasm-fs`，无
  BroadcastChannel 响亮 throw，Node/非浏览器注入
  channel/构造器；channel 有 unref 时调用不阻
  Node 退出）；句柄 `flushExclusive({authorized?,
  opfs?,force?,confirmDeletes?})` 在 Web Lock
  （`navigator.locks`，缺省名 `sa-wasm-fs-flush`）
  内串行 flush 两作用域（OPFS 先行分区 paths，
  授权 flush 不再代写 OPFS 误标作用域；空作用域
  不通知），成功后按作用域广播
  `{type:"sa-wasm-fs-flushed",id,scope,paths}`；
  `announce(scope,result|paths)` 手工广播锁外
  flush。接收方忽略自 id 与异类/畸形消息，缺省
  自动 `fsCheckExternal` 后把 `(message,check)` 交
  `onExternal`——是否 `fsReloadExternal`（dirty
  安全）由消费方决定，本面不自动重载/覆盖。无
  Web Locks 时 `requireLock:true` 响亮拒绝，否则
  无锁运行且 `stats().unlockedFlushes` 计数披露
  不冒充独占；接收错误走 `onError`/stats 不崩页；
  `uninstall()` 摘监听、自建 channel 关闭。面在
  懒 chunk；实测同 e2e37 形 wasm 2610B 不变、主
  glue 27531→**27829B**、chunk 61085→**66447B**；
  test_wasm **231/231**（228 不退化 +3）；Chrome
  159 真 OPFS+真 BroadcastChannel+真
  navigator.locks：main=42 flushed=notes/hello.txt
  locked=1 sent=1 scope=opfs paths=notes/hello.txt
  external=notes/hello.txt received=1 checks=1
  reloaded=notes/hello.txt back=hello-web lsKeys=0。
- **拖放/文件输入导入 + 导出（cluster 45）**：picker
  不是唯一真用入口。`api.fsImportFiles(files,{into?,
  overwrite?,maxFiles?,maxFileBytes?,maxTotalBytes?})`
  收 FileList / DataTransfer / File 可迭代（拖放、
  `<input type=file>`，含 `webkitRelativePath` 目录形），
  无需 File System Access 支持（Safari/Firefox 亦可）；
  整批预检（caps 缺省 1000 文件/32MiB 单文件/64MiB
  总量、路径逃逸、批内重复含 NFC+小写折叠重复、
  已有目标缺省拒绝 `{overwrite:true}` 才覆写、父为
  文件）后才读字节，拒批零导入；写中 quota 失败
  throw 带 `error.imported` 部分清单。落点同三层：
  授权/OPFS 根下进内存 overlay（dirty，flush 写回，
  不入 localStorage），否则模拟 FS。
  `api.fsExportFile(path,{name?,type?})` 回
  `{path,name,type,size,bytes,blob}`（缺失/目录响亮）；
  `api.fsDownloadFile(path)` Blob+anchor 下载
  （document/URL 可注入，无浏览器面响亮指 fsExportFile）；
  `api.fsInstallDropImport(target,{into?,overwrite?,
  onImport?,onError?})` 接 dragover/drop（preventDefault
  + dropEffect copy），句柄 `stats()/uninstall()`。
  面在懒 chunk（stub async）；实测同 e2e37 形 wasm
  2610B 不变、主 glue 27829→**29047B**、chunk
  66447→**74931B**；test_wasm **234/234**（231 不退化
  +3）；Chrome 159 真 File/DataTransfer/OPFS：
  main=42 imported=new.txt|deep.txt conflict=true
  flushed=notes/hello.txt|new.txt|deep.txt
  newBack=dropped sim=in/a.txt exp=a.txt:5:alpha
  blob=5 drops=1 dropImported=dropped/d.txt
  dropBack=dropdata lsNew=0。残余：目录拖放的
  webkitGetAsEntry 递归未接（FileList/相对路径形已接）；
  导入不保留 mtime/权限。
- **导入/导出七组探针（cluster 46，lion 99121）**：
  ①授权根导入先过外部扫描预检：外部新增（预载后
  出现/被排除）同名/折叠目标缺省拒批，
  `{overwrite:true}` 导入亦回 `externalConflicts`
  且 flush 仍 external-added/external-modified 冲突、
  `{force:true}` 才覆盖——导入覆写不静默盖外部新
  内容。②部分导入 throw 带 `error.imported/
  remaining/failed/createdDirs`，同批 `{resume:true}`
  重试跳过已导入同内容（`skipped`）、异内容拒，
  收敛不重写；模拟 FS quota 失败目标不变、无截断
  文件可见。③caps 按实际读入字节复核（File.size
  谎报/NaN 拒），串行逐文件读-写，峰值内存一文件
  + overlay 副本而非整批。④导入名须相对文件路径：
  绝对形、任意 `..` 段、尾斜杠目录项全拒批；存名
  NFC 规范形（NFD 相对路径与 NFC 孪生同目标）。
  ⑤`fsExportFile` bytes 为副本（改之不污染 overlay/
  Blob），type 缺省按小扩展名表猜且 `typeGuessed`
  明示、未知 octet-stream，不冒充存的 mime。
  ⑥`fsDownloadFile` 文件名清洗为裸名（分隔符/敌对
  字符去除），revokeObjectURL 延迟（缺省 1000ms，
  可注入）防取消下载，anchor click 抛错亦清理。
  ⑦drop 只认 Files 拖拽（文本 dragover 不
  preventDefault、文本 drop 计 `ignored`），嵌套/
  双装同一 drop 只导入一次，`uninstall()` 真摘。
  实测同 e2e37 形 wasm 2610B 不变、主 glue
  29047→**29059B**、chunk 74931→**80717B**；
  test_wasm **238/238**（234 不退化 +4）；Chrome
  159 真 File/OPFS/DataTransfer：main=42
  e1ext=true extConf=external-added flushConf=true
  extBefore=external extAfter=mine
  nfc=in/café.txt|in/a.md
  exp=text/markdown:true:hello ignored=1 drops=1
  imported=1 lsExt=0。残余：排除表内外部新增扫描
  不见（flush probe 仍冲突）；webkitGetAsEntry
  递归未接；导入不保留 mtime/权限。
- **目录拖放递归（cluster 47）**：`fsImportFiles` 接
  `DataTransferItem.webkitGetAsEntry()` 条目树（drop
  面同路），`readEntries` 循环至空批递归展开进同一
  整批预检；items 带条目时条目优先于 `dt.files`
  （同文件加结构，不重复导入），无条目时
  FileList/getAsFile 面不变。条目数/深度 caps
  （`{maxEntries}` 缺省 10000、`{maxDepth}` 缺省 32）
  与遍历错误在读字节前拒批零导入；空目录保留，
  结果回 `directories`，授权/OPFS 根下 flush 真建
  （含空目录）。也可直接传单个条目/条目可迭代。
  实测同 e2e37 形 wasm 2610B 不变、主 glue 29059B
  不变、chunk 80717→**85057B**；test_wasm
  **241/241**（238 不退化 +3）；Chrome 159 真
  File/OPFS：main=42 imported=proj/a.txt|
  proj/sub/b.txt directories=proj|proj/empty|
  proj/sub aBack=alpha bBack=beta emptyOk=true
  capErr=true lsProj=0（合成 DataTransfer 的
  webkitGetAsEntry 为 null，目录树以条目形对象+
  真 File 验证，真拖放手势 headless 未证延续）。
  残余：导入不保留 mtime/权限。
- **混合 items 与同名根目录（cluster 48，lion
  99225 两点）**：items 逐项判定——有条目走条目
  树，`webkitGetAsEntry()` 为 null/抛错时回退
  `getAsFile()`（结果回 `fallbackFiles`，不再因
  兄弟项有条目而静默漏文件）；文件项两者皆无
  响亮拒批零导入。同名（折叠）根目录在同一批
  合并：不相交文件同落一处，结果回
  `mergedDirectories`；其中重复文件目标仍整批
  预检拒批零导入。`maxEntries` 计每个条目含
  目录，`maxDepth` 按 fullPath 段数（根=1 段）。
  实测 wasm 2610B、主 glue 29059B 不变、chunk
  85057→**85938B**；test_wasm **244/244**（241
  不退化 +3）；Chrome 159 真 File/OPFS：
  main=42 imported=proj/a.txt|loose.txt|proj/b.txt
  fallback=loose.txt merged=proj aBack=alpha
  bBack=beta looseBack=loose emptyOk=true
  unreadErr=true dupErr=true lsProj=0。
- **折叠目录规范化 + ZIP 整目录带走/带入（cluster
  49，lion 99311 A–F 补注后修三洞）**：A 口径
  `lsProjKeys` = localStorage 含 proj 键数（OPFS
  内容不入 localStorage 之证）。修：①空/非 file
  items 不再吞 `dt.files`（回退之）；②折叠目录
  拼写规范化（既有拼写优先、否则首见，文件父段
  按规范名改写，proj/Proj 真合并，
  `mergedDirectories` 报保留的全规范路径）；
  ③批内 file-vs-directory、父为批内文件整批
  预检拒批（此前只查预存）；④`maxDepth` 覆盖
  fallback/FileList/ZIP 相对路径（into 不计，
  与条目口径一致；fallback 不计 maxEntries、
  计 maxFiles；合并两根 maxEntries 计 2）。
  原子边界不变：预检类零导入，中途读错/实际
  cap/quota/resume 异内容 partial 带
  `error.imported/remaining/failed/createdDirs`。
  新增 `api.fsExportZip(path,{includeRoot?,name?,
  date?,maxFiles?,maxTotalBytes?})` 整目录（或单
  文件/根）打 ZIP：stored 条目+CRC-32+UTF-8 名，
  空目录保留，隐含父目录补齐，caps 缺省
  1000/64MiB，zip64 需求响亮拒；FS 无 per-file
  mtime，条目日期固定 1980-01-01（`{date}` 可给，
  不冒充存的时间）。`api.fsDownloadZip` 同
  download 清洗/延迟 revoke。
  `api.fsImportZip(file|blob|bytes,{into?,overwrite?,
  resume?,caps})` 读 stored/deflate
  （DecompressionStream），中央目录 caps 预检、
  全条目解压+size+CRC 校验后才进
  `fsImportFiles` 同一整批预检（折叠重复/已有/
  外部冲突/resume 同口径）；zip-slip（绝对/`..`/
  盘符）、symlink/非普通条目、加密、多盘、zip64、
  损坏 CRC 全整包拒零导入。导入峰值内存为整包
  + caps 内解压总量（先全校验后写的取舍，明示）。
  面在懒 chunk；实测 wasm 2610B 不变、主 glue
  29059→**29895B**、chunk 85938→**105584B**；
  test_wasm **248/248**（244 不退化 +4）；
  Chrome 159 真 File/OPFS：main=42
  imported=proj/a.txt|proj/b.txt merged=proj
  zip=proj.zip:proj/a.txt|proj/b.txt:407
  zipImported=restored/proj/a.txt|restored/proj/b.txt
  emptyItems=loose.txt fvdErr=true aBack=alpha
  bBack=beta rbBack=beta emptyOk=true
  lsProjKeys=0。残余：ZIP 写出 stored 无压缩
  （读入支持 deflate）；导入不保留 mtime/权限；
  真拖放手势 headless 未证。
- **全量差分 harness 入仓 + 最新头重跑（cluster
  50）**：`tools/wasm_differential.py`（cluster
  11/15/19 证据目录脚本泛化入仓）：sci 语料全部
  @main 程序同二进制三跑——interp `sa run` 基准、
  `build-wasm`、Node 经 glue 默认 host
  （cap_fs/cap_net/cap_host 全授）运行，stdout/rc
  逐字对照（fallible main 多值归一、302 seeded
  队列、interp-timeout 口径工具头明写）。Cluster49
  头 1db1dbc5 fresh interp 基准重跑（语料
  sci-corpus c0dd0c13）：**1936 程序，1930
  build-ok，1928 match / 2 DIFF / 6 build-fail**；
  2 DIFF 仍为 181_file_descriptor_raii js+rosetta
  两份（interp fd_read 桩返 3 vs 真 /dev/null
  error 形，已知差形）；6 build-fail 全前端预期
  拒绝 demo（205/207/226/227/243/502）。wasm
  总量 1438351B。明细
  `~/workspace/sa-wasm-evidence/diff-cluster49/`
  （summary/full json + log）。1708/1708 为
  cluster11 print-only comparable 旧读数，已被
  本全量口径取代。
- **流式 inflate + ZIP 导出压缩（cluster 51，
  komodo 99372 残余）**：`fsImportZip` deflate
  条目改流式解压边读边计数——上限为中央目录
  声明 size（解压前已过 maxFileBytes/累计
  maxTotalBytes 预检），实际字节一过声明即
  `reader.cancel()` 中止并响亮拒整包，错误带
  `streaming abort at N bytes seen`；declared
  小/actual 巨大条目峰值保留 = 声明 + 一个引擎
  chunk，不再整条物化后才比长度。CRC 逐 chunk
  增量折叠（无二次扫描）；stored 条目
  comp 长过声明亦预检拒（不复制）。import
  caps（maxFiles/maxFileBytes/maxTotalBytes）
  校验非负整数/Infinity，NaN/负/小数响亮拒。
  `api.fsExportZip(path,{compress:true})` 经
  CompressionStream deflate（不小于 stored 时
  保留 stored，结果回 `compressedFiles`；此形
  返回 Promise，await 两形皆可；无
  CompressionStream 响亮拒），`fsDownloadZip`
  同步/压缩两形同路。实测 wasm 2610B、主 glue
  29895B 不变、chunk 105584→**108506B**；
  test_wasm **251/251**（248 不退化 +3：4MiB
  实际/声明 10 流式中止 seen<1MiB+stored 谎报
  拒、compress 往返+download、caps 校验+CRC/
  截断拒）；Chrome 159 真 File/OPFS：
  main=42 storedSize=131381 zipSize=524
  compressed=1 abortSeen=65536（4MiB 实际在
  64KiB chunk 处中止）bombAbsent=true
  bigOk=true lsProjKeys=0。残余：chunk 粒度由
  引擎定（峰值含一个 chunk，明示）；导入不
  保留 mtime/权限；真拖放手势 headless 未证。
- **mtime 保留（cluster 52）**：关闭历簇「导入不
  保留 mtime」残余。模拟 FS 值形 `f:<mtimeMs>:<b64>`
  （旧 `f:<b64>` 仍可读，lastModified=null）；overlay
  条目带 lastModified（授权/OPFS 预载取真文件值）。
  `fsImportFiles` 默认保留 File.lastModified
  （目录拖放 entry 形同路，`{preserveMtime:false}`
  关；无效戳忽略不拒批），结果回 `mtimes`，
  resume 同内容亦收敛元数据（`mtimeUpdated`）。
  `fsExportFile` 回 `lastModified` + 带戳 `file`
  （File 构造可用时）。ZIP 导出逐条目盖存储 mtime
  （无戳固定 1980-01-01，`{date}` 覆盖全部），
  导入读 DOS 日期回 mtime（2 秒粒度、本地时，
  DOS 格式固有限制）。新写入（wasm/种子）盖当前
  时间。残余：权限仍不保留；授权/OPFS flush 后
  真文件 mtime 为回写时刻（File System Access
  无 utimes，盖不回去，明示）；真拖放手势
  headless 未证。实测 wasm 2610B、主 glue
  29895→30767B、chunk 108506→110447B；
  test_wasm **254/254**（251 不退化 +3）；Chrome
  159 真 File/OPFS BROWSER_OK main=42
  mtimeKept/expMtime/fileMtime/zipBack/zipBackB
  全 true、lsProjKeys=0。
- **权限 mode 保留（cluster 53）**：关闭历簇「权限
  不保留」残余（web 面可携带的范围）。模拟 FS 值形
  `f2:<mtimeMsOrEmpty>:<modeOctal>:<b64>` / 目录
  `d2:<modeOctal>`（独立前缀，旧 `f:`/`d:` 值仍可读，
  mode=null）；overlay 条目带 mode。`fsImportFiles`
  默认保留 File.mode（ZIP external attrs 经此路，
  目录 mode 同路，`{preserveMode:false}` 关；无效
  mode 忽略不拒批；源无 mode 时不剥已有 mode），
  结果回 `modes`，resume 同内容收敛 mode
  （`modeUpdated`，与 mtime 一次写）。ZIP 导出
  external attrs 盖存储 mode（无 mode 默认
  0o644/0o775），导入读 unix 权限位（DOS-only
  档案高半字为零 → mode=null 不是 0）。新面
  `api.fsStat(path)`（dir/size/lastModified/mode/
  executable，不存在回 null）与
  `api.fsChmod(path,mode|null)`（同步，主 glue；
  模拟 FS 真改，授权/OPFS 路径只记 overlay 并回
  `appliedTo:"overlay",flushApplies:false`——
  File System Access 无 chmod，不冒充真文件已改）。
  种子 `webFsFiles` 值可为 `{text|bytes,mode,
  lastModified}`。rename 带 mode+mtime。残余：
  授权 flush 后真文件权限不变（FSA 无 chmod）；
  真拖放手势 headless 未证。实测 wasm 2610B、
  主 glue 30767→34471B（fsStat/fsChmod 同步面）、
  chunk 110447→112976B；test_wasm **257/257**
  （254 不退化 +3）；Chrome 159 真 File/OPFS
  BROWSER_OK main=42 modeKept=true statMode=755
  exec=true chmodApplied=overlay
  flushApplies=false zipRun=755 zipDoc=640
  lsProjKeys=0。
- **fsWatch + 差分 harness 六修（cluster 54）**：
  `api.fsWatch(cb,{path?,recursive?,storageEvents?,
  eventTarget?})` 同步主 glue，关闭 watch 残余
  （模拟 + overlay 层）。`vfsSet`/`vfsRemove` 统一
  发事件：程序 fd/sa_fs 写、import、chmod（type
  `chmod`）、rename（set+remove 对）、delete 均在
  写落地后同步发 `{type:create|modify|delete|chmod,
  path,dir,size,lastModified,mode,source}`；quota
  等失败写不发。授权/OPFS preload、外部 reload、
  revoke 从懒 chunk 发 source
  `preload`/`external`/`revoke`；flush 不改 overlay
  内容故不发。跨标签模拟 FS 变更走 storage 事件
  （source `storage`，发起标签不触发故不双发；
  `eventTarget` 可注入探针）。path 过滤 +
  recursive（缺省 true），回调抛错隔离并计入
  handle `errors`，`unsubscribe()` 幂等摘监听。
  File System Access 无 watch：真外部编辑仍走
  `fsCheckExternal`/`fsInstallCrossTab` 的
  onExternal，不冒充。实测 wasm 2610B、主 glue
  34471→38025B（e2e 形）、chunk
  112976→113933B；test_wasm **260/260**
  （257 不退化 +3）；Chrome 159 真 OPFS/File/
  iframe-storage BROWSER_OK main=42
  ev=create:notes:preload|create:notes/hello.txt:
  preload|modify:notes/hello.txt:local|
  create:proj:local|create:proj/run.sh:local|
  create:proj/doc.txt:local|chmod:proj/run.sh:
  local|create:other.txt:storage
  unsubQuiet=true lsProjKeys=0。
  同簇 BEAR 六处修 `tools/wasm_differential.py`：
  ①路径参数化（--corpus/--exe/--out 或
  SA_DIFF_CORPUS/SA_DIFF_EXE，缺省由脚本位置推导，
  无 home 字面量）；②summary 钉
  backend_head+corpus_head（git rev-parse 或
  --backend-head/--corpus-version 覆盖）；
  ③临时名唯一（mkdtemp run dir、per-item build
  目录隔离 sa-authfs.mjs 同名、per-item batch
  文件）；④run_batch 单项超时（每程序独立 Node
  进程，--item-timeout 缺省 10s，超时杀进程计
  wasm-timeout 不拖整 chunk）；⑤match 与
  both-trap 分计（match_detail exact/seeded-302/
  interp-timeout 子计数，标题行分开打）；
  ⑥sa_print_bytes 字节累积一次解码（跨 print
  切分的 UTF-8 多字节不损坏）。最新头全量差分
  重跑读数见证据 cluster54（summary 钉头）。
- **watch 三点 + symlink（cluster 55）**：lion 99556
  三点亲核皆真缺口并修：①rename 改单事件
  `{type:"rename",path,oldPath}` 两侧落地后发，
  回调不再见瞬态双见（旧 set+remove 对退役）；
  ②watch path 过滤 NFC+lowercase 折叠（同 import
  重复键），未存在路径可先订、异拼写 create 可见，
  `ev.path` 保留存储拼写，rename 任一侧命中即发；
  ③opt-in `{coalesceMs}` 按路径合并突发（create+
  delete 抵消、delete+create 读 modify、create+
  modify/chmod 保持 create，`coalesced`/`pending`
  计数，`flush()` 同步排空，unsubscribe 丢弃
  pending），缺省 0 同步契约不变；`errors` 累计
  按订阅隔离。自选净项 symlink（模拟层）：
  `api.fsSymlink(target,path,{overwrite?,mode?,
  lastModified?})`/`fsReadlink`/`fsLstat`
  （`fsStat(path,{follow:false})` 同），值形
  `l2:<mtime>:<mode>:<b64 target>`；目标相对且
  限根内（绝对/盘符/逃逸响亮拒），悬空/成环
  follow 读作不存在、lstat 可见，程序写穿透到
  目标，中间组件 link 解析，rename/delete 作用
  于 link 本身，import overwrite 替换 link 不穿透
  （防静默写目标）。ZIP 导出盖 symlink 条目
  （0o120777），导入 symlink 条目落 link（逃逸
  目标整包拒，resume 同目标 skip）。授权/OPFS
  根下建 link 响亮拒（FSA/OPFS 无 symlink 创建，
  不以目标字节冒充文件 flush；全根 OPFS load 后
  模拟 link 面不可用，披露）。实测 wasm 2610B、
  主 glue 38025→46858B（e2e 形）、chunk
  113933→117446B；test_wasm **263/263**
  （260 不退化 +3）；Chrome 159 真 OPFS/File
  BROWSER_OK main=42 link=a.txt linkBytes=alpha
  zipLink=a.txt cev=create:c.txt pend=1 coal=2
  aBack=echo hi lsProjKeys=0。
- **54571 行形读数**（合成链式 5456 函数，komodo 全 hello
  源码/计数不在手，披露）：修复前 build-wasm >240s 未完
  （dedup 全局 refine O(函数²) + 无上限单用内联造巨函数 +
  coalesce 超线性）；修复后（SCC 顺序 dedup、批量独立内联
  + body 上限 256、线性 rebuild、coalesce 槽上限 128）
  build 中位 1.67s、wasm 226698B、glue 8106B，Node rc=42
  instantiate 1.47ms / run 10.55ms，Chrome 159 真机 rc=42
  （virtual-time 下 instantiate 读数失真，披露）。

OPFS 已落地（cluster 34，见上条）：async 预载形——工作集载入
内存 overlay、dirty flush 回写，代价是崩溃丢未回写数据 + 预载
体积/时延；OPFS 同步访问句柄（`createSyncAccessHandle`）仅
Worker 内可用，未用。IndexedDB 仍只存授权句柄。小文件/配置/
存档类 localStorage（同步、跨会话、零预载）；大文件走 OPFS；
真本地文件走用户授权。三层同虚拟 FS 接口，SA 面不变。

### 网络请求：fetch 异步面 + seeded 预取

- 同步面：`sa_http_client_req_send`/`sa_http_fetch_bytes` 先消费 seeded
  预取队列 `options.httpPrefetch=[{url,method,status,headers,body}]`
  （与 http server seeded 对称）；Node 无 seed 走 curl；浏览器无 seed
  返回错误码 2/6 + `hostError()`（无同步 fetch，废弃的同步 XHR 不用）。
- 异步面：`api.prefetchHttp(url|{method,url,headers,body})` 真 fetch 后
  入 seeded 队列，随后 SA 同步 send 直接命中；`api.httpSendAsync(...)`
  Promise 形返回 `{status,headers,body,text()}`。
  extern 异步形 `req_send_async`+`async_poll`+`async_take_response`
  浏览器走真 fetch：op 在 JS 事件循环上完成，SA 须跨事件循环轮次 poll
  （紧 poll 循环会饿死 fetch），take 未完成响亮错误 2。
- websocket/SSE 异步句柄表：`sa_http_client_websocket_connect(_v2)` +
  `sa_http_websocket_read/write/poll_v2/close_v2/free(_v2)`，
  `sa_http_client_sse_post/read/poll/status/free`。有 WebSocket/fetch
  流时真连（消息/分片入队），或 seeded 队列
  `{websocketMessages:[...]}` / `{sseChunks:[...],sseStatus}`。
  读非阻塞：ws 空队列返回 3（先 poll_v2，events bit0=可读），
  SSE read 运行中返回 0 字节、poll done 0=运行/1=完成/2=错误；
  ws 发送帧经 `api.websocketSent()` 取回（seeded 形断言用）。
  CORS/混合内容仍受浏览器同源策略约束，host 不绕过。

### 网页用法示例

```js
import { instantiateSaWasm } from './prog.wasm.glue.mjs';
const bytes = await (await fetch('prog.wasm')).arrayBuffer();
const api = await instantiateSaWasm(bytes, {}, ['cap_fs', 'cap_net'], {
  fsRoot: 'myapp',                       // localStorage 前缀隔离
  webFsFiles: { 'config.txt': 'seed' },  // 首次 seed，不覆盖存档
  onStdout: (t) => console.log(t),
});
await api.prefetchHttp('https://api.example.com/data'); // SA 同步 send 命中
const rc = api.instance.exports.main();
const files = api.webFsFiles();          // 导出虚拟 FS 快照
```

## 布局（`sa.layout` custom section 同步声明）

- `word = i64` tagged int（与 SA 原生布局一致）；`ptr = i64` 装零扩展 i32 线性偏移，null = 0。
- 0..1024 空指针守卫/静态保留；静态数据 packed 自 1024 起；
  heap bump 起点 = `max(1024, align8(静态末尾))`，8 对齐、零填充、`memory.grow` 按需。
- memory 导出名 `memory`，非 shared，maximum 16384 页（1 GiB）。
- ADT `{tag = kind<<56 | ctor_tag, payload@8}`；小标量 kind 进 tag 空间
  （0=int 1=bool 2=char 3=byte 4=tag 5=option-char 6=unit 7=ptr）。
- 数组 `{len, cap, elems@16}`；闭包 `{code_index, ncaptures, captures@16}` + table/`call_indirect`。
- load/store/memcpy/memset/atomic base 先查 `[0, 2^32)` 再 wrap，越界响亮 trap，不别名。

## 异常三类

1. SA exception：panic/panic_msg 置导出全局 `sa_exn_flag/code/msg_ptr/msg_len` 后 trap；
   opt-in 第二形态 `SA_WASM_EXN=try_table` 改 throw 导出 tag `sa_exn_tag(code,msg_ptr,msg_len)`
   （glue `isSaExn/saExnArgs`），默认 exn-flag 不变。
2. wasm trap（越界/除零/伪造 ptr）：`sa_exn_flag = 0`。
3. JS throw（host extern 抛出）：glue 包裹，`sa_exn_flag = 0`。

fallible 多值 `(status, value)`；`?` 在 fallible 帧传播 status；
在非 fallible 帧按 interp 语义把 status 作帧返回值（main rc = status），
`early_return` 同理返回 1。

## extern capability import

- 只导入被 call 的 extern（按需登记）；capability mask 对齐 cap-dump，
  编进 import module 名：`sa` / `sa_cap_fs` / `sa_cap_net` / `sa_cap_fs_net`，
  另 wasm 侧第三类 `cap_host`（bit 4，module 名后缀 `_cap_host` 可与 fs/net 组合）。
- 归类（cluster 13，提案待 muse/bear 裁定）：`fd_*`/`sqlite3_*`/`dlopen`/`dlsym`/
  `dlclose` → `cap_fs`；`signal`、`npm_*`、`sa_js_*` 及 JS-handle 精确名
  （`ee_new`/`ee_on`/`ee_emit`/`ee_max_listeners`/`os_user_info`/`ui_username`/
  `hash_new`/`hash_update`/`hash_digest`/`buf_length`）→ `cap_host`。
  `cap_contract` 注解面仍只有 FS/NET，前端校验不变。
- 未授予 capability 实例化 LinkError 响亮失败（glue 先 grant 检查响亮 throw）；
  `sa.capability` custom section 列 extern 与 required 并集，module 名同步。
- 线程面（`sa_task_*`/`sa_chan_*`/`sa_sync_*`/`sa_coop_*`/`pthread_*`/`sa_thr_*`，
  共 55 个）内建同步运行时随模块发射，不需 host；不假装并行（见限制）。
- compress（gzip/zlib/raw stored deflate，brotli fmt=4 返回 8）与 multipart
  （parse/builder/buffer 全面）内建运行时随模块发射，镜像 interp 语义
  （builder boundary 为 `----sa-std-multipart-0-<handle>`，interp 含 pid，
  boundary 不入可比数据）；签名不符的同名 extern 仍走 host import。

## shrink（默认全开，`emit_wasm_stage 0..4` 可分级）

可达裁剪 → capability 敏感去重 → 单用内联 → 复查不动点 + dead-assign 消除；
另有发射期常量折叠（除零不折，保留 trap）。无根 library 不裁，保导出。

## 覆盖与验证（2026-12-26）

- sa_std 全量 287 个 .sa 逐个 build-wasm：ok 281，发射类缺口清零；
  残余 6 为前端 borrow verify（UseAfterMove，`check`/`build-asm` 同样拒绝，非 wasm 缺口）。
- 语料 @main 1936 程序全数定性（cluster 15 残余 38 逐个清）：
  comparable（extern ⊆ `sa_print_bytes`）1898 interp vs Node wasm 逐字全 match；
  externs-other 28 经默认 host 全可跑，27 与 interp 逐字 match，
  181 差一形（interp `fd_read` 桩恒返 3，真 fs 读 /dev/null 返 0，披露）；
  interp-timeout 4 中 http server ×2 以 seeded 队列跑通（输出与 demo 逻辑
  期望逐字，响应体 `data: first\n\ndata: second\n\n`），
  minim_task107 ×2 有限慢跑（interp ~8s rc=0，wasm ~17–35ms rc=0，match）；
  build-fail 6 全前端预期拒绝 demo（cyclic import ×2 / DuplicateDef ×2 /
  CapabilityMismatch / bare crossdir import，非 wasm 缺口）。
  合计 1930 可跑、1929 match、1 已披露差形、6 前端拒绝。
- test_wasm 128/128（Node）；Chrome for Testing 159 headless 真机探针每簇跑通
  （cluster 15：183/185/186/302 seeded 浏览器内逐字）。

## 残余 38 定性表（cluster 15，1936 语料口径）

| 类 | 数 | 定性 |
|---|---|---|
| build-fail | 6 | 前端预期拒绝 demo（205/207/226/227/243/502），非 wasm 缺口 |
| interp-timeout | 4 | 302 http server ×2 seeded 队列清；minim_task107 ×2 慢跑误报，wasm/interp 均 rc=0 |
| externs-other | 28 | 默认 host 全覆盖（下表），27 match + 181 已披露差形 |

| 类 | demo | extern | 定性 |
|---|---|---|---|
| cap_fs | 181 fd RAII / 182 mmap | `fd_open`/`fd_read`/`fd_close`/`mmap`/`munmap` | 默认 host Node fs 同步（cluster 14）；浏览器 localStorage 虚拟 FS（cluster 25） |
| cap_host | 183 signal | `signal` | 合成句柄表（cluster 15），不投递 OS 信号 |
| cap_fs | 185 dlopen | `dlopen`/`dlsym`/`dlclose` | 合成句柄表（cluster 15），不加载原生库 |
| cap_fs | 186 sqlite | `sqlite3_prepare`/`sqlite3_step`/`sqlite3_finalize` | 合成句柄表（cluster 15），step 恒 101，不碰 DB 文件 |
| cap_net | 301 http client / 302 http server | `sa_http_client_*`（12）/ `sa_http_server_*`（13） | client Node curl 同步 / 浏览器 seeded 预取 + fetch 异步（cluster 14/25）；server seeded 队列（cluster 15），真 socket 须 host 供给 |
| cap_host | 496–501 npm os/path/util | `npm_totalmem`/`npm_parallelism`/`npm_isabs`/`npm_iseq`/`npm_ns_isabs`/`npm_ns_iseq` | 默认 host 纯 JS（cluster 14） |
| cap_host | 965–968 npm handle | `ee_*`/`os_user_info`/`ui_username`/`hash_*`/`buf_length`/`sa_js_*` | 默认 host JS 句柄表（cluster 14） |

真 host 残余（默认 host 不做、须调用方供给）：真 OS 信号投递、真动态加载、
真 sqlite、http server 真 socket accept、sa_fs chown/link 面（watch cluster 54/55、symlink 模拟层 cluster 55 已落地）。
websocket/SSE 在 1936 语料中无 demo（计数为 0），cluster 25 已给异步句柄表形。

## 性能读数（cluster 15，Node v24.22.1，stage 0 vs 4）

`SA_WASM_STAGE=0..4` 选 shrink 级（默认 4）。冷编为 build-wasm 进程
中位（5 次），instantiate/run 为 Node 中位（20 次，去首）。

| prog | stage | wasm B | glue B | 冷编 ms | instantiate ms | run ms |
|---|---|---|---|---|---|---|
| hello | 0 | 559 | 30974 | 23.56 | 0.119 | 0.013 |
| hello | 4 | 559 | 30974 | 21.17 | 0.112 | 0.006 |
| fib | 0 | 718 | 30982 | 20.95 | 0.130 | 0.010 |
| fib | 4 | 712 | 30982 | 21.44 | 0.077 | 0.006 |
| vtable | 0 | 1063 | 30982 | 21.3 | 0.097 | 0.004 |
| vtable | 4 | 1057 | 30982 | 21.94 | 0.112 | 0.006 |
| 964_multipart | 0 | 27346 | 32231 | 27.75 | 0.432 | 0.086 |
| 964_multipart | 4 | 22305 | 31800 | 52.11 | 0.256 | 0.082 |
| minim_task107 | 0 | 1052 | 30909 | 11.86 | 0.402 | 22.425 |
| minim_task107 | 4 | 1037 | 30909 | 12.61 | 0.338 | 16.578 |
| 302_http_server | 0 | 4025 | 32589 | 22.02 | 0.178 | 0.047 |
| 302_http_server | 4 | 3993 | 32589 | 24.62 | 0.265 | 0.078 |

glue 约 31KB（默认 host 全面，cluster 14/15）；shrink 对大模块体积
收益明显（964: 27346→22305，-18%），小模块近零。

cluster 16 起 glue 按需发射默认 host 面：只含模块实际 import 的
extern 的 face 与 helper（无默认 face 时整段 saDefaultHost 不发射，
`defaultHostExterns` 只列实际存在的 face）。读数：hello glue
30974→5954B（-81%），npm_isabs 单 face 8651B，967 handle 12511B，
302 http server 14016B（原 32589B），181 fd 10035B。

cluster 17 起基本块 dispatch 做 fallthrough 优化：转移到顺序下一块
不发射 pc-set/br/br_table（嵌套块布局下自然落入），条件分支一侧
为下一块时只对另一侧做条件 dispatch。读数（Node v24.22.1，
instantiate+run 20 次合计）：10M 迭代求和循环 459.7→~189ms
（-59%，原生 ASM 同程序 20 次进程 user 约 115ms 含启动），
fib(25) 约 20→19ms（以 call/return 为主，收益小）；体积
bench_loop 683→668B、fib 714→706B、964_multipart 22305→21305B。
Chrome 159 真机 bench_loop 20 次 main 210.7ms、fib 15.6ms，
输出逐字一致。

## 已知限制（诚实留债）

- `release` no-op：bump 不回收（arena checkpoint / stack 窄形恢复是最小还债形）。
- atomic 为普通序列降级（memory 非 shared、无线程簇，ordering 不可观测）；
  shared 落地须换真 atomic；float atomic 响亮报错。
- 线程同步模型：sleep/yield/select 超时不走墙钟；supervised sink 永不触发；
  `sa_thr_exit` trap 不 unwind；chan cap 只记不 enforce。
- `call_indirect` 无 carried_sig 时同 arity 歧义响亮报错（有 carried_sig 则收窄校验）。

cluster 18 起可归约 CFG 发射结构化控制流（嵌套 block/loop/if
替代 pc dispatch）：前向跳转目标是恰在目标块前关闭的 block
构造（br 跳出即落目标块），自然循环 [header..latch] 是 loop
构造（回边 = br 到 loop 即 continue，出口 br 到前向目标块）；
构造按区域嵌套（循环内目标块在 loop 内打开，header 自身的
目标块在 loop 外打开）。不可归约形状（跳入循环中部、回跳
非 header、循环范围不连续/非层叠、不可达块）回退 dispatch，
计数写入 `sa.controlflow` custom section
（structured_funcs/dispatch_funcs），不静默；
`SA_WASM_NO_STRUCTURED=1` 强制 dispatch（A/B），
`SA_WASM_STRUCTURED_STATS=1` 打印计数到 stderr。读数
（Node v24.22.1，instantiate+run 20 次）：10M 求和循环
dispatch ~189ms → 结构化 ~118ms（再 -38%，相对 cluster 16
前 459.7ms 累计 -74%）；fib(25) 约 19ms 不变（call/return
为主）；964_multipart 体积 21359→19766B（-7.5%，
30 结构化 / 2 dispatch 函数），运行约 6ms 同级。语料差分
抽样（comparable 每 8 取 1，214 程序）interp 对照 214/214
match，样本函数结构化 374 / dispatch 1。Chrome for Testing
159.0.8154.112 真机 bench_loop/964 BROWSER_OK 输出逐字。

cluster 19 起 locals 合并（槽复用）：首遍一 (name,width) 一槽，
name 级 CFG backward liveness 后同 wty 且从不同时活跃的槽图着色
共享索引，第二遍按着色发射（激活顺序不变）。param 保持 ABI
索引；scratch/status 槽（名含 `$`）钉住不合并（读写是发射器
内部行为，不在 IR operand 集）；读前未定义的名字是 live-in，
不会与读前定义的槽合并。计数写入 `sa.controlflow`
（`locals=before>after`），不静默；`SA_WASM_NO_COALESCE=1`
强制单遍形（A/B）。1936 语料全量差分回归（结构化控制流后）：
1928 match、2 DIFF（181 fd_read interp 桩差形，js/rosetta 两份，
已披露）、6 build-fail（前端预期拒绝 demo），与 cluster 15
口径一致（其 1 差形只计 rosetta 一份）。locals 总数
34127→31572（-7.5%）；同 payload 口径语料 wasm 字节
1966479→1925589 中合并本身 -2290B 量级（payload 计数每模块
约 +11B，相对 cluster 18 净 +21750B，已披露）；bench_loop/fib
体积不变、运行同级，964 -24B 运行同级。test_wasm 143/143；
Chrome for Testing 159.0.8154.112 真机 bench_loop/964
BROWSER_OK 输出逐字。

cluster 24 起元数据 custom section 默认紧凑形：`sa.layout`
payload 为 `v1 adt8 arr16 clo16 mem16384 heap1024 kind<<56`，
`sa.controlflow` 为 `s=<structured> d=<dispatch> l=<locals before>><after>`，
`sa.capability` 每 extern 一行 `<name> <cap> <module>` + `required=` 行；
完整声明以本文为准，`SA_WASM_METADATA=full` 恢复旧 verbose payload
（审计形）。旧 verbose 文本每模块约 245B（hello 形占 44%）；
1936 语料 build-ok 1930 全量 A/B：1871698→1436762B（-23.2%），
1930 模块全变小、无一变大，单模块最少 -199B；变化模块差分
1930/1930 输出逐字。test_wasm 161/161；Chrome for Testing
159.0.8154.112 真机 832/1803 紧凑形 BROWSER_OK 输出逐字。
return_call 尾调用已评估暂不落地：Node v24/Chrome 159 支持，
但引擎支持面不齐（Safari/Firefox 未验）且 MoonBit 亦以
contification 替代，模块级校验失败风险大于收益。
