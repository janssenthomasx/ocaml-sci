/* sa_pty interpreter helpers.
 *
 * OCaml's Unix module has no ioctl binding, and a PTY cannot be
 * opened without one: a fresh /dev/ptmx slave is locked until
 * TIOCSPTLCK, its number comes from TIOCGPTN, the window size is
 * TIOCGWINSZ/TIOCSWINSZ, and the child's controlling terminal is
 * TIOCSCTTY.  These stubs are the minimal ioctl/poll surface the
 * interpreter needs; all policy and bookkeeping stays in OCaml.
 * The ASM backend does the same work with raw syscalls.
 *
 * Convention: 0 (or a non-negative value) on success, -errno on
 * failure.  File descriptors arrive as Unix.file_descr, which is
 * an int on Unix platforms.
 */

#include <errno.h>
#include <poll.h>
#include <sys/ioctl.h>
#include <termios.h>

#include <caml/mlvalues.h>

#ifndef TIOCGPTN
#define TIOCGPTN 0x80045430
#endif
#ifndef TIOCSPTLCK
#define TIOCSPTLCK 0x40045431
#endif

/* ioctl(fd, request, (int)arg) */
CAMLprim value sa_pty_ioctl_int(value fd, value request, value arg)
{
  int rc = ioctl(Int_val(fd), (unsigned long)Long_val(request),
                 Int_val(arg));
  if (rc < 0)
    return Val_int(-errno);
  return Val_int(0);
}

/* ioctl(fd, request, &(int)arg) -- TIOCSPTLCK takes an int*. */
CAMLprim value sa_pty_ioctl_ptr_int(value fd, value request, value arg)
{
  int v = Int_val(arg);
  int rc = ioctl(Int_val(fd), (unsigned long)Long_val(request), &v);
  if (rc < 0)
    return Val_int(-errno);
  return Val_int(0);
}

/* TIOCGPTN: the pts number for a ptmx master. */
CAMLprim value sa_pty_pts_number(value fd)
{
  unsigned int n = 0;
  if (ioctl(Int_val(fd), TIOCGPTN, &n) < 0)
    return Val_int(-errno);
  return Val_int((int)n);
}

/* TIOCGWINSZ packed as cols | (rows << 16). */
CAMLprim value sa_pty_winsize_get(value fd)
{
  struct winsize ws;
  if (ioctl(Int_val(fd), TIOCGWINSZ, &ws) < 0)
    return Val_int(-errno);
  return Val_int((int)ws.ws_col | ((int)ws.ws_row << 16));
}

/* TIOCSWINSZ with zero pixel dimensions, as openpty/winsize do. */
CAMLprim value sa_pty_winsize_set(value fd, value cols, value rows)
{
  struct winsize ws;
  ws.ws_col = (unsigned short)Int_val(cols);
  ws.ws_row = (unsigned short)Int_val(rows);
  ws.ws_xpixel = 0;
  ws.ws_ypixel = 0;
  if (ioctl(Int_val(fd), TIOCSWINSZ, &ws) < 0)
    return Val_int(-errno);
  return Val_int(0);
}

/* poll(2) for readability on the master, mapped to the sa_pty
 * event bits: 1 readable (POLLIN), 2 hangup/error (POLLHUP|POLLERR).
 * Unix.select cannot distinguish hangup from readable data. */
CAMLprim value sa_pty_poll(value fd, value timeout_ms)
{
  struct pollfd pfd;
  int rc;
  pfd.fd = Int_val(fd);
  pfd.events = POLLIN;
  pfd.revents = 0;
  rc = poll(&pfd, 1, Int_val(timeout_ms));
  if (rc < 0)
    return Val_int(-errno);
  {
    int events = 0;
    if (pfd.revents & POLLIN)
      events |= 1;
    if (pfd.revents & (POLLHUP | POLLERR))
      events |= 2;
    return Val_int(events);
  }
}
