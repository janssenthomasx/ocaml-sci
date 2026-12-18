# sa_thr_* thread primitives (komodo relay 62292定版)

Static ASM: clone + futex, FS TCB. Dynamic link mode: FS belongs to
libc, so create/join/detach/yield/tls_set/after_fork_child return
-ENOSYS (-38), tls_get/self_id return 0, exit is exit_group.
Interp: synchronous model (create runs entry immediately with
tls/errno/tid swapped); semantics below hold except concurrency.

All status returns are i32: 0 success, negative errno failure.
These primitives never touch sa_last_errno (except that failing
bare-fd/fs exits write the per-thread errno slot when sa_thr_* is
declared).

## S1 (landed)

- sa_thr_create(entry: ptr, arg: u64, stack_bytes: u64, out_handle: ptr) -> i32
  entry(arg) -> u64, SysV stack alignment at entry. stack_bytes 0 =
  8MiB; nonzero rounded up to page, minimum 256KiB, maximum 1GiB
  (-EINVAL above). Guard page below stack. Failure: *out_handle = 0,
  return -errno, no half-built handle.
- sa_thr_join(handle: ptr, out_result: ptr) -> i32
  Blocks until exit, writes one-word result (out_result may be 0),
  reclaims stack/TCB. Join/detach claim exactly once; second claim
  or bad handle returns -EINVAL (-22).
- sa_thr_detach(handle: ptr) -> i32
  Same claim rule; thread reclaims its own mapping on exit (or
  detach reclaims if already finished).
- sa_thr_exit(result: u64) -> noreturn
  Worker: like returning result from entry. Main thread: exit_group
  with result as exit code (whole process ends).
- sa_thr_self_id() -> u64  gettid, cached in TCB. Tid may be reused
  after exit; owner comparison / short-term key only.
- sa_thr_yield() -> i32  sched_yield.
- sa_thr_tls_get() -> u64 / sa_thr_tls_set(v: u64) -> i32
  One word per thread. Main thread TCB is installed in _start before
  main, so self_id/tls/errno work with no thread ever created.
- sa_last_errno() -> i32  per-thread slot when sa_thr_* declared
  (bare fd/fs failure exits write the calling thread slot).
- sa_thr_after_fork_child() -> i32
  Call first in fork child: clears heap spinlock, legacy thread
  globals and callback queue, reseeds rand state, clears errno,
  reinstalls main TCB/FS with new tid. Caller mutex/cond blocks held
  by vanished threads stay locked (pthread semantics).

## S2 (next)

sa_thr_mutex_*/sa_thr_cond_* on caller-allocated 32-byte zeroed
blocks, futex three-state mutex, cond_wait(c, m, timeout_ms).

S1 note: the TCB page is intentionally not unmapped on join/detach
so a second claim reads the claim word and returns -EINVAL instead
of dereferencing freed memory; cost is one page per created thread.
A registry that reclaims TCB pages is a later unit.

## S2 (landed)

- sa_thr_mutex_init(m) / sa_thr_cond_init(c) -> i32: zero 32B block
  (zeroed block is already initialized). Null -> -EINVAL.
- sa_thr_mutex_lock(m) -> i32: futex three-state, blocks.
  Non-recursive; self-relock deadlocks (try_lock is the probe).
- sa_thr_mutex_try_lock(m) -> i32: 0 or -EBUSY (-16).
- sa_thr_mutex_unlock(m) -> i32: wakes one waiter. Unlock by
  non-owner is undefined (caller wrapper checks owner).
- sa_thr_mutex_owner(m) -> u64: holder tid, 0 when free.
- sa_thr_cond_wait(c, m, timeout_ms: i64) -> i32: atomically
  releases m and waits; reacquires m before returning, including on
  timeout (-ETIMEDOUT -110). timeout_ms -1 waits forever, 0 returns
  -ETIMEDOUT after release/reacquire. Spurious wakeups allowed;
  loop on predicate. Caller must hold m (wrapper checks owner).
- sa_thr_cond_signal(c) / sa_thr_cond_broadcast(c) -> i32: wake
  one / all; need not hold m. Cond block layout: seq+0 futex int,
  waiters+8 dword count maintained by cond_wait; signal/broadcast
  skip the futex WAKE syscall when no waiter is registered.
- Mutex/cond work in dynamic mode too (futex + gettid, no FS).
  Interp synchronous model: lock of held mutex returns -EBUSY
  instead of blocking; cond_wait unlocks, returns -ETIMEDOUT for
  finite timeout (0 spurious for infinite), relocks.
