# sa_unix_* process exits (komodo Unix order)

Negative errno returns (same style as sa_thr_*); failures also write
the raw errno to the sa_last_errno slot. Success does not clear it.

- sa_unix_fork() -> i32: parent gets child pid > 0, child gets 0
  with the after-fork reset already applied (heap lock cleared,
  legacy thread globals and callback queue cleared, rand reseeded,
  errno cleared, main TCB/FS reinstalled static mode). Dynamic mode
  forks through libc fork@PLT. Fork only from the main thread;
  caller mutex/cond blocks held by vanished threads stay locked.
- sa_unix_execve(path, path_len, argv, argv_len, envp, envp_len)
  -> i32: only returns on failure (-errno). argv/envp are
  (ptr,len) 16-byte entry vectors; envp null inherits, envp non-null
  with len 0 is an empty environment. No PATH search. argv_len >= 1,
  argv[0] may differ from path. Total staging over 1MiB returns
  -E2BIG (-7). SIGPIPE disposition is NOT reset (POSIX execve
  semantics; spawn/pty children do reset, external programs there
  keep the normal disposition).
- sa_unix_waitpid(pid, out_status, options) -> i32: child pid,
  0 for WNOHANG with no state change (out_status untouched), or
  -errno (ECHILD -10, EINTR -4, not retried). out_status may be
  null; writes the raw status i32. Options only WNOHANG|WUNTRACED|
  WCONTINUED (1|2|8), else -EINVAL. Do not mix with handle wait on
  the same child (they ECHILD each other).
- sa_unix_kill(pid, sig) -> i32: 0 or -errno (ESRCH -3, EPERM -1,
  EINVAL -22). pid < 0 is a process group, pid 0 the caller's
  group, sig 0 is an existence probe.
- sa_unix_setsid() -> i32: new sid/pgid or -EPERM.
- sa_unix_setpgid(pid, pgid) / sa_unix_getpgid(pid) /
  sa_unix_getsid(pid) -> i32: value or -errno.
- sa_unix_exit(code) -> noreturn: _exit semantics, no flushing.

Interp: real fork/execve/waitpid/kill via Unix + unix_stubs.c raw
waitpid. In a fork child, exit paths _exit (never return into the
host) and sa_print_bytes writes straight to fd 1.

Handle registries (spawn/pty tables) are NOT cleared in the fork
child: the tables are copied, and their pid/fd entries still refer
to the parent's children and shared fds. The frontend
after_fork_child step must forget the parent's child table; using a
stale handle in the child can close a shared fd or steal the
parent's wait.

## spawn with stdio/env

- sa_unix_spawn(path, path_len, argv, argv_len, envp, envp_len,
  cfg) -> i32: child pid > 0 or -errno. Same argv/envp vector
  shape and 1MiB staging cap (-E2BIG) as sa_unix_execve; no PATH
  envp null inherits, non-null len 0 is empty. Unlike
  execve, SIGPIPE is reset to SIG_DFL in the child by default
  (spawn/create_process semantics).
- cfg null inherits stdio and cwd. cfg is 64 bytes: stdin/
  stdout/stderr i32 at 0/4/8 (-1 inherit, -2 /dev/null, -3 close
  in child, >= 0 dup2 that fd onto the slot; sources are first
  duped to >= 10 so swaps work), flags u32 at 12 (1 = setsid, 16 = exec_fail_127 prerr+127, close i32 table at 40/48, reserved 36/56 zero,
  2 = keep SIGPIPE disposition; other bits -EINVAL), cwd ptr
  at 16 + cwd_len u64 at 24 (null/0 inherits), pgid i32 at 32
  (0 none, -1 own pid as new group, > 0 join group; setsid and
  pgid together is -EINVAL). flags bit 4 = close_fds: after
  stdio setup the child closes every fd >= 3 (close_range,
  loop fallback); the internal error pipe is CLOEXEC and is
  the only survivor until exec. flags bit 8 = PATH search
  (execvpe-style): only when path contains no slash; PATH is
  taken from envp (inherited env when envp is null), unset
  PATH defaults to /bin:/usr/bin, an empty element means the
  current directory, elements over 4000 bytes are skipped,
  path_len over 1024 is -EINVAL. Candidates are tried in
  order; final errno prefers EACCES, then ENOEXEC, then
  ENOENT. No /bin/sh fallback on ENOEXEC (frontend does
  that where wanted). A slash in path always execs directly.
- Setup/exec failure (bad stdio fd, chdir, setsid/setpgid,
  execve) is reported synchronously: spawn returns -errno
  (also in sa_last_errno) and the child is reaped, so a failed
  spawn leaves no zombie and no pid to wait on. A successful
  spawn is waited with sa_unix_waitpid(pid, ...), not handles.

## PTY master fd + exec SIGPIPE

- sa_pty_master_fd(handle, &out_fd) -> i32: status codes mirror
  sa_pty_pid (0 ok, 1 null out, 2 bad handle); out_fd i32 preset
  -1. The fd is borrowed: owned by the session, valid only while
  the handle lives, close only via sa_pty_close (closing it
  yourself leaves a stale registry entry that can hit a reused
  fd number). Dup it if you need your own. No CLOEXEC: close it
  yourself before fork+exec if the child must not inherit it.
- sa_std_process_exec_command_ext resets SIGPIPE to SIG_DFL
  before exec (matching Unix.execv/create_process); on exec
  failure it returns 127 with the disposition already default.
  Interp spawn/pty children reset likewise.

## Signal delivery

Pending-bit model: handlers only set a bit; the frontend polls
and delivers callbacks at safe points.

- sa_signal_watch(sig) -> i32: install bit-setting handler, no
  SA_RESTART (blocking calls return EINTR). 0 or -errno.
- sa_signal_pending() -> u64: atomically take and clear the
  mask; bit 1 << (sig - 1).
- sa_signal_pending_peek() -> u64: plain load of the mask,
  no clear; for hot polling without a locked exchange.
- sa_modstate_slot(key) -> ptr: pointer to the u64 value cell
  for key (created zeroed if absent, 64 keys max, null when
  full). The cell address is stable for the process lifetime;
  cache it and load/store directly. get/set_u64 stay as the
  compatible pair over the same cells.
- sa_signal_ignore(sig) / sa_signal_default(sig) -> i32:
  SIG_IGN / SIG_DFL, also clears the pending bit.
- sa_alarm(ms) -> i32: setitimer(ITIMER_REAL), ms 0 disarms,
  max 86400000. Watch SIGALRM (14) first or the default kills.
- sa_setitimer(which, interval_ns, value_ns, &old_interval,
  &old_value) -> i64 and sa_getitimer(which, &interval, &value)
  -> i64: full itimer exits, which 0=REAL 1=VIRTUAL 2=PROF,
  times are i64 nanoseconds (value 0 disarms, interval is the
  repeat period), 0 success / -errno failure (also in
  sa_last_errno). Set fills the replaced old interval/value
  (old ptrs may be null and are then skipped; the frontend
  always passes non-null), get fills current interval/value.
  Negative times or which outside 0..2 give -EINVAL; null get
  ptrs give -EFAULT. Kernel timeval resolution truncates the
  sub-microsecond remainder; reported values saturate at
  INT64_MAX ns.
- sig must be 1..64 except 9, 19, 32, 33 (else -EINVAL).
  Watching synchronous signals (SEGV/BUS/FPE/ILL) is allowed
  but dangerous in interp (breaks host stack-overflow checks).
- sa_term_epoll_wait interrupted by a watched signal returns
  status 4 (interrupted) and writes sa_last_errno = 4, instead
  of a fake zero-event timeout.
- Fork: dispositions inherited, pending mask cleared in child,
  itimer not inherited. Exec: caught resets to SIG_DFL, ignored
  stays, ITIMER_REAL survives. Handler is process-wide; pending
  is global, not per-thread.
- Interp installs real host dispositions; restore defaults
  when done or the host keeps them.

## ioctl

- sa_ioctl(fd, request, buf) -> i32: whitelisted terminal
  requests only, negative errno returns. Ptr requests (buf must
  point to >= 36 writable bytes, null gives -EFAULT): TCGETS
  0x5401 / TCSETS 0x5402 / TCSETSW 0x5403 / TCSETSF 0x5404
  (kernel termios, 36 bytes: iflag/oflag/cflag/lflag u32 at
  0/4/8/12, line u8 at 16, cc[19] at 17), TIOCGWINSZ 0x5413 /
  TIOCSWINSZ 0x5414 (rows/cols/xpixel/ypixel u16), FIONREAD
  0x541B (int out), TIOCGPGRP 0x540F / TIOCSPGRP 0x5410 /
  TIOCGSID 0x5429 (pid_t in/out). Int-arg requests carry the
  value in the buf slot itself: TCSBRK 0x5409, TCXONC 0x540A,
  TCFLSH 0x540B, TIOCSCTTY 0x540E. Any other request is
  -EINVAL; the whitelist is deliberate (no arbitrary kernel
  struct ioctls). Bad fd is -EBADF, non-tty -ENOTTY.

## lockf + net errno

- sa_unix_lockf(fd, cmd, len) -> i32: POSIX fcntl record lock
  from the current file offset, len 0 = to EOF (negative len
  locks backwards). cmd mirrors OCaml Unix.lock_command order:
  0 F_ULOCK, 1 F_LOCK (blocking write), 2 F_TLOCK, 3 F_TEST
  (0 if lockable, -EACCES if another process holds a conflicting
  lock), 4 F_RLOCK (blocking read), 5 F_TRLOCK; other cmd is
  -EINVAL. Returns 0 or -errno (conflict -EAGAIN/-EACCES,
  deadlock -EDEADLK), also written to sa_last_errno. POSIX
  semantics: locks are per-process, closing any fd for the file
  releases them, fork children do not inherit, and the same
  process re-locking does not block against itself (unlocking
  once releases all). This is the lockf/record-lock family, not
  flock(2): the two do not conflict with each other on Linux.
- Net family failures now write the raw errno to sa_last_errno
  on both routes (ASM map_err writes the slot before compressing
  to status 1-6, matching fs; interp errno table covers the
  network range), so EADDRINUSE (98) and ECONNREFUSED (111) are
  distinguishable even though both return status 6. Hardcoded
  handle/parse errors that never reach a syscall still do not
  write the slot.
- sa_std_fd_as_raw validity probe is fcntl F_GETFD; it no
  longer takes (and leaks) a flock LOCK_SH on the fd.

## Descriptor basics

Negative errno returns, also written to sa_last_errno; success
does not clear the slot. Names follow komodo 62841 item 8.

- sa_pipe(&out_fds, flags) -> i32: pipe2, out is 2 x i32
  [read, write], prefilled [-1, -1] on failure. flags only
  O_NONBLOCK (2048) | O_CLOEXEC (524288), else -EINVAL;
  null out is -EFAULT.
- sa_dup2(oldfd, newfd, flags) -> i32: flags 0 (dup2) or
  O_CLOEXEC (dup3); returns newfd. oldfd == newfd with
  O_CLOEXEC validates the fd and sets FD_CLOEXEC.
- sa_fcntl(fd, cmd, arg) -> i32: whitelist F_DUPFD 0,
  F_GETFD 1, F_SETFD 2, F_GETFL 3, F_SETFL 4,
  F_DUPFD_CLOEXEC 1030; other cmd -EINVAL (record locks are
  sa_unix_lockf). Returns the fcntl result / new fd.
- sa_umask(mask) -> i32: previous mask, never fails, does
  not write the errno slot.
- sa_stat(&path, path_len, &out) follows links,
  sa_lstat does not, sa_fstat(fd, &out): out is the raw
  144-byte x86-64 kernel struct stat (dev 0, ino 8,
  nlink 16, mode u32 24 with type bits, uid 28, gid 32,
  rdev 40, size 48, blksize 56, blocks 64, atime sec/nsec
  72/80, mtime 88/96, ctime 104/112, reserved zero).
  Unlike sa_fs_metadata (lstat, perm-only mode, rdev 0),
  mode here is the full st_mode. path_len over 4095 is
  -ENAMETOOLONG, empty path -ENOENT, null out -EFAULT.
- sa_access(&path, path_len, mode) -> i32: faccessat(AT_FDCWD,
  path, mode, 0); mode is F_OK 0 / X_OK 1 / W_OK 2 / R_OK 4
  bits, invalid bits -EINVAL from the kernel. Real uid/gid
  (no AT_EACCESS), matching Unix.access.
- sa_chmod(&path, path_len, mode) -> i32: fchmodat(AT_FDCWD,
  path, mode, 0), follows links. sa_fchmod(fd, mode) -> i32:
  fchmod. Mode is the permission/special bits; the kernel
  masks the rest. Path rules as sa_stat (over 4095
  -ENAMETOOLONG, empty -ENOENT, null -EFAULT).
- sa_sigprocmask(how, set, &old) -> i32: how 0 block / 1
  unblock / 2 setmask, set and *old are u64 masks with bit
  (sig-1); old may be null. sa_sigpending(&out) -> i32: kernel
  blocked-and-pending mask, not cleared by reading (unlike
  sa_signal_pending, the delivered-handler bits). Null out is
  -EFAULT. Masks are per-thread, inherited across fork/exec.
- Exit paths (main return, sys_exit, sa_sys_exit,
  sa_unix_exit, panics/fatals) use exit_group (231): a worker
  calling exit, or main returning beside live workers, ends
  the whole process. Thread return / sa_thr_exit still exits
  only the thread.
- SIGPIPE disposition is not touched at startup (stock OCaml
  parity); spawn/pty/psc children reset it to SIG_DFL before
  exec, execve does not.
- sa_fs_mkfifo ASM now issues mknod S_IFIFO|mode (was
  syscall 80 chdir, a silent wrong success).

## Terminal restore + unsetenv (2026-12-19, komodo 0.1.48 externals)

Semantics mirror ococ `lib/term_stubs.c` / `lib/pty_stubs.c` exactly
(komodo relay 67342, verified against 0.1.48 source):

- `sa_term_restore_install(&seq: ptr, seq_len: u64) -> i32`: copies the
  caller-supplied restore escape sequence (cap 255 bytes), records
  owner=getpid(), saves stdin (fd 0) termios if it is a tty (failure is
  silent; a repeat install whose tcgetattr fails keeps the old termios),
  and installs handlers for SIGHUP/SIGINT/SIGQUIT/SIGABRT/SIGBUS/SIGFPE/
  SIGSEGV/SIGTERM. Always returns 0, never fails. Repeat install
  overwrites sequence/owner/termios and reinstalls. Backend for
  `ocaml_term_restore_install : string -> unit`.
- `sa_term_restore_set_active(active: i64) -> i32`: only sets the active
  flag, always 0. Backend for `ocaml_term_restore_set_active : bool -> unit`.
- Handler: only when active and getpid()==owner (fork child does not
  restore the parent terminal): clears active, single write of the
  sequence to stdout, tcsetattr(stdin, TCSANOW, saved). Regardless of
  active/owner it then resets the disposition to SIG_DFL, unblocks the
  signal and re-raises (fallback exit 128+signo), so exit status/core
  behaviour is unchanged; inactive signals therefore die by default
  disposition. Interp route exits 128+signo instead of re-raising.
- `sa_unsetenv(&key: ptr, key_len: u64) -> i32`: like glibc unsetenv with
  the result swallowed: always 0, absent name is a no-op, empty/equals
  names are no-ops. Backend for `ocaml_unsetenv : string -> unit`.
  (`sa_env_remove_var` keeps its 0/1 status shape.)
