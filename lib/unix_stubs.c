#define _GNU_SOURCE
/* sa_unix_* interpreter helpers: raw waitpid status (OCaml's
 * Unix.waitpid loses the core-dump bit and has no WCONTINUED),
 * setpgid/getpgid/getsid (no OCaml bindings).
 * Convention: negative return is -errno. */

#include <errno.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>
#include <signal.h>
#include <stdint.h>
#include <stdatomic.h>
#include <sys/time.h>
#include <fcntl.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

/* waitpid(pid, options) -> (ret, raw_status); ret<0 is -errno,
 * ret=0 is WNOHANG with no state change (status untouched). */
CAMLprim value sa_unix_waitpid_raw(value pid, value options)
{
  int status = 0;
  pid_t rc = waitpid((pid_t)Int_val(pid), &status, Int_val(options));
  value pair = caml_alloc_tuple(2);
  if (rc < 0) {
    Store_field(pair, 0, Val_int(-errno));
    Store_field(pair, 1, Val_int(0));
  } else {
    Store_field(pair, 0, Val_int((int)rc));
    Store_field(pair, 1, Val_int(status));
  }
  return pair;
}

CAMLprim value sa_unix_setpgid(value pid, value pgid)
{
  if (setpgid((pid_t)Int_val(pid), (pid_t)Int_val(pgid)) < 0)
    return Val_int(-errno);
  return Val_int(0);
}

CAMLprim value sa_unix_getpgid(value pid)
{
  pid_t rc = getpgid((pid_t)Int_val(pid));
  if (rc < 0)
    return Val_int(-errno);
  return Val_int((int)rc);
}

CAMLprim value sa_unix_getsid(value pid)
{
  pid_t rc = getsid((pid_t)Int_val(pid));
  if (rc < 0)
    return Val_int(-errno);
  return Val_int((int)rc);
}

/* sa_signal_*: pending-bit delivery. Handler only sets a bit;
 * no SA_RESTART so blocking calls return EINTR. */
static _Atomic uint64_t sa_signal_pending_bits;
static void sa_signal_handler(int sig)
{
  atomic_fetch_or_explicit(&sa_signal_pending_bits,
                           (uint64_t)1 << (sig - 1),
                           memory_order_relaxed);
}
static int sa_signal_valid(int sig)
{
  return sig >= 1 && sig <= 64 && sig != 9 && sig != 19
         && sig != 32 && sig != 33;
}
static int sa_signal_install(int sig, int mode)
{
  struct sigaction act;
  if (!sa_signal_valid(sig)) return -22;
  act.sa_handler = mode == 0 ? sa_signal_handler
                   : mode == 1 ? SIG_IGN : SIG_DFL;
  sigemptyset(&act.sa_mask);
  act.sa_flags = 0;
  if (sigaction(sig, &act, NULL) < 0) return -errno;
  if (mode != 0)
    atomic_fetch_and_explicit(&sa_signal_pending_bits,
                              ~((uint64_t)1 << (sig - 1)),
                              memory_order_relaxed);
  return 0;
}
CAMLprim value sa_signal_watch_c(value sig)
{ return Val_int(sa_signal_install(Int_val(sig), 0)); }
CAMLprim value sa_signal_ignore_c(value sig)
{ return Val_int(sa_signal_install(Int_val(sig), 1)); }
CAMLprim value sa_signal_default_c(value sig)
{ return Val_int(sa_signal_install(Int_val(sig), 2)); }
CAMLprim value sa_signal_pending_c(value unit)
{
  uint64_t bits = atomic_exchange_explicit(&sa_signal_pending_bits, 0,
                                           memory_order_relaxed);
  (void)unit;
  return caml_copy_int64((int64_t)bits);
}
CAMLprim value sa_signal_pending_peek_c(value unit)
{
  uint64_t bits = atomic_load_explicit(&sa_signal_pending_bits,
                                       memory_order_relaxed);
  (void)unit;
  return caml_copy_int64((int64_t)bits);
}
/* Test-and-clear a single pending bit (TUI SIGWINCH); other bits
 * stay for sa_signal_pending. */
CAMLprim value sa_signal_peek_c(value sig)
{
  uint64_t bit = (uint64_t)1 << (Int_val(sig) - 1);
  uint64_t old = atomic_fetch_and_explicit(&sa_signal_pending_bits, ~bit,
                                           memory_order_relaxed);
  return Val_int((old & bit) != 0);
}
CAMLprim value sa_signal_clear_c(value unit)
{
  (void)unit;
  atomic_store_explicit(&sa_signal_pending_bits, 0, memory_order_relaxed);
  return Val_unit;
}
CAMLprim value sa_sigprocmask_c(value how, value set, value out)
{
  sigset_t s, old;
  uint64_t bits = (uint64_t)Int64_val(set);
  int i, h;
  sigemptyset(&s);
  for (i = 1; i <= 64; i++)
    if (bits & (1ULL << (i - 1))) sigaddset(&s, i);
  h = Int_val(how);
  if (h < 0 || h > 2) return Val_int(-22);
  if (sigprocmask(h == 0 ? SIG_BLOCK : h == 1 ? SIG_UNBLOCK : SIG_SETMASK,
                  &s, &old) < 0)
    return Val_int(-errno);
  bits = 0;
  for (i = 1; i <= 64; i++)
    if (sigismember(&old, i) == 1) bits |= 1ULL << (i - 1);
  memcpy(Bytes_val(out), &bits, 8);
  return Val_int(0);
}
CAMLprim value sa_sigpending_c(value out)
{
  sigset_t s;
  uint64_t bits = 0;
  int i;
  if (sigpending(&s) < 0) return Val_int(-errno);
  for (i = 1; i <= 64; i++)
    if (sigismember(&s, i) == 1) bits |= 1ULL << (i - 1);
  memcpy(Bytes_val(out), &bits, 8);
  return Val_int(0);
}
CAMLprim value sa_alarm_c(value ms)
{
  struct itimerval it;
  long v = Long_val(ms);
  if (v < 0) return Val_int(-22);
  it.it_interval.tv_sec = 0; it.it_interval.tv_usec = 0;
  it.it_value.tv_sec = v / 1000;
  it.it_value.tv_usec = (v % 1000) * 1000;
  if (setitimer(ITIMER_REAL, &it, NULL) < 0) return Val_int(-errno);
  return Val_int(0);
}


/* sa_setitimer/sa_getitimer (komodo 63514): i64 nanoseconds,
 * which 0=REAL 1=VIRTUAL 2=PROF; out is 16 bytes holding
 * interval_ns then value_ns (old values for set).  Negative
 * times or which outside 0..2 give -EINVAL; sub-microsecond
 * remainder truncates; reported values saturate at INT64_MAX. */
static void sa_itimer_store(struct timeval *tv, int64_t ns)
{
  tv->tv_sec = (time_t)(ns / 1000000000LL);
  tv->tv_usec = (suseconds_t)((ns % 1000000000LL) / 1000LL);
}
static int64_t sa_itimer_load(const struct timeval *tv)
{
  if (tv->tv_sec < 0) return 0;
  if (tv->tv_sec > 9223372036LL) return INT64_MAX;
  return (int64_t)tv->tv_sec * 1000000000LL
       + (int64_t)tv->tv_usec * 1000LL;
}
CAMLprim value sa_setitimer_c(value which, value interval_ns,
                              value value_ns, value out)
{
  struct itimerval it, old;
  int64_t interval = Int64_val(interval_ns);
  int64_t val = Int64_val(value_ns);
  int w = Int_val(which);
  if (w < 0 || w > 2 || interval < 0 || val < 0) return Val_int(-22);
  sa_itimer_store(&it.it_interval, interval);
  sa_itimer_store(&it.it_value, val);
  if (setitimer(w, &it, &old) < 0) return Val_int(-errno);
  int64_t pair[2];
  pair[0] = sa_itimer_load(&old.it_interval);
  pair[1] = sa_itimer_load(&old.it_value);
  memcpy(Bytes_val(out), pair, 16);
  return Val_int(0);
}
CAMLprim value sa_getitimer_c(value which, value out)
{
  struct itimerval cur;
  int w = Int_val(which);
  if (w < 0 || w > 2) return Val_int(-22);
  if (getitimer(w, &cur) < 0) return Val_int(-errno);
  int64_t pair[2];
  pair[0] = sa_itimer_load(&cur.it_interval);
  pair[1] = sa_itimer_load(&cur.it_value);
  memcpy(Bytes_val(out), pair, 16);
  return Val_int(0);
}

/* sa_ioctl: whitelisted terminal requests only.  buf is a 64-byte
 * OCaml bytes block copied in/out by the interpreter; int-arg
 * requests pass the value in arg instead.  Returns ioctl result
 * or -errno. */
#include <sys/ioctl.h>
#include <string.h>
CAMLprim value sa_ioctl_buf_c(value fd, value request, value buf)
{
  unsigned long req = (unsigned long)Long_val(request);
  char tmp[64];
  int rc;
  memset(tmp, 0, sizeof tmp);
  memcpy(tmp, Bytes_val(buf), 64);
  rc = ioctl(Int_val(fd), req, tmp);
  if (rc < 0) return Val_int(-errno);
  memcpy(Bytes_val(buf), tmp, 64);
  return Val_int(rc);
}
CAMLprim value sa_ioctl_int_c(value fd, value request, value arg)
{
  unsigned long req = (unsigned long)Long_val(request);
  int rc = ioctl(Int_val(fd), req, (void *)(intptr_t)Long_val(arg));
  if (rc < 0) return Val_int(-errno);
  return Val_int(rc);
}

/* dup fd to a fresh descriptor >= min (F_DUPFD_CLOEXEC), for
 * spawn stdio shuffling where source may equal a target slot.
 * Returns new fd or -errno. */
CAMLprim value sa_unix_dup_min_c(value fd, value minfd)
{
  int rc = fcntl(Int_val(fd), F_DUPFD_CLOEXEC, Int_val(minfd));
  if (rc < 0) return Val_int(-errno);
  return Val_int(rc);
}

/* spawn close_fds: close every fd >= 3 except keep (the xerr
 * pipe write end, which is CLOEXEC).  close_range(2) with a
 * loop fallback for old kernels.  Child-side only, best effort. */
#include <limits.h>
#include <sys/syscall.h>
CAMLprim value sa_unix_close_fds_c(value keep)
{
  int k = Int_val(keep);
#ifdef SYS_close_range
  int ok = 1;
  if (k > 3 && syscall(SYS_close_range, 3u, (unsigned)(k - 1), 0u) < 0)
    ok = 0;
  if (syscall(SYS_close_range,
              (unsigned)(k + 1 < 3 ? 3 : k + 1), ~0u, 0u) < 0)
    ok = 0;
  if (ok) return Val_unit;
#endif
  {
    long maxfd = sysconf(_SC_OPEN_MAX);
    long fd;
    if (maxfd < 0 || maxfd > 1048576) maxfd = 1048576;
    for (fd = 3; fd < maxfd; fd++)
      if (fd != k) close((int)fd);
  }
  return Val_unit;
}

/* descriptor basics: sa_pipe/sa_dup2/sa_fcntl/sa_stat family.
 * Negative return is -errno; stat writes the raw x86-64 kernel
 * struct stat (144 bytes) into the caller's bytes block. */
#include <sys/stat.h>
CAMLprim value sa_pipe_c(value flags, value out)
{
  int fds[2];
  if (pipe2(fds, Int_val(flags)) < 0) return Val_int(-errno);
  memcpy(Bytes_val(out), fds, sizeof fds);
  return Val_int(0);
}
CAMLprim value sa_dup2_c(value oldfd, value newfd, value flags)
{
  int o = Int_val(oldfd), n = Int_val(newfd), fl = Int_val(flags);
  int rc;
  if (fl == 0) rc = dup2(o, n);
  else if (o == n) {
    if (fcntl(o, F_GETFD) < 0) return Val_int(-errno);
    rc = fcntl(o, F_SETFD, FD_CLOEXEC);
    if (rc >= 0) rc = n;
  } else rc = dup3(o, n, O_CLOEXEC);
  if (rc < 0) return Val_int(-errno);
  return Val_int(rc);
}
CAMLprim value sa_fcntl_c(value fd, value cmd, value arg)
{
  int rc = fcntl(Int_val(fd), Int_val(cmd), (long)Int_val(arg));
  if (rc < 0) return Val_int(-errno);
  return Val_int(rc);
}
CAMLprim value sa_stat_c(value path, value follow, value out)
{
  struct stat st;
  int rc = Int_val(follow) ? stat(String_val(path), &st)
                           : lstat(String_val(path), &st);
  if (rc < 0) return Val_int(-errno);
  memset(Bytes_val(out), 0, 144);
  memcpy(Bytes_val(out), &st, sizeof st < 144 ? sizeof st : 144);
  return Val_int(0);
}
CAMLprim value sa_access_c(value path, value mode)
{
  if (faccessat(AT_FDCWD, String_val(path), Int_val(mode), 0) < 0)
    return Val_int(-errno);
  return Val_int(0);
}
CAMLprim value sa_chmod_c(value path, value mode)
{
  if (fchmodat(AT_FDCWD, String_val(path), (mode_t)Int_val(mode), 0) < 0)
    return Val_int(-errno);
  return Val_int(0);
}
CAMLprim value sa_fchmod_c(value fd, value mode)
{
  if (fchmod(Int_val(fd), (mode_t)Int_val(mode)) < 0)
    return Val_int(-errno);
  return Val_int(0);
}
CAMLprim value sa_fstat_c(value fd, value out)
{
  struct stat st;
  if (fstat(Int_val(fd), &st) < 0) return Val_int(-errno);
  memset(Bytes_val(out), 0, 144);
  memcpy(Bytes_val(out), &st, sizeof st < 144 ? sizeof st : 144);
  return Val_int(0);
}
