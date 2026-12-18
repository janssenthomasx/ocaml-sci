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
