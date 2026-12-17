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

/* sa_std_net_interface_addresses_json interpreter helper: getifaddrs
 * snapshot as JSON text (empty string on failure). Schema matches
 * sa_std/net/net_info.sai. */
#include <arpa/inet.h>
#include <ifaddrs.h>
#include <net/if.h>
#include <netinet/in.h>
#include <stdio.h>
#include <string.h>
#include <sys/socket.h>

#include <caml/alloc.h>
#include <caml/memory.h>

CAMLprim value sa_ifaddrs_json(value unit)
{
  CAMLparam1(unit);
  struct ifaddrs *list = NULL;
  char buf[16384];
  size_t used = 0;
  int first = 1;
  (void)unit;
  if (getifaddrs(&list) != 0)
    CAMLreturn(caml_copy_string(""));
  used += (size_t)snprintf(buf + used, sizeof(buf) - used, "[");
  for (struct ifaddrs *ifa = list; ifa; ifa = ifa->ifa_next) {
    if (!ifa->ifa_addr)
      continue;
    int fam = ifa->ifa_addr->sa_family;
    if (fam != AF_INET && fam != AF_INET6)
      continue;
    char addr[INET6_ADDRSTRLEN] = "";
    char mask[INET6_ADDRSTRLEN] = "";
    char bcast[INET6_ADDRSTRLEN] = "";
    int prefix = 0;
    unsigned scope = 0;
    const unsigned char *mp = NULL;
    size_t mlen = 0;
    if (fam == AF_INET) {
      struct sockaddr_in *sin = (struct sockaddr_in *)ifa->ifa_addr;
      inet_ntop(fam, &sin->sin_addr, addr, sizeof(addr));
      if (ifa->ifa_netmask) {
        struct sockaddr_in *m = (struct sockaddr_in *)ifa->ifa_netmask;
        inet_ntop(fam, &m->sin_addr, mask, sizeof(mask));
        mp = (const unsigned char *)&m->sin_addr;
        mlen = 4;
      }
      if ((ifa->ifa_flags & IFF_BROADCAST) && ifa->ifa_broadaddr) {
        struct sockaddr_in *b = (struct sockaddr_in *)ifa->ifa_broadaddr;
        inet_ntop(fam, &b->sin_addr, bcast, sizeof(bcast));
      }
    } else {
      struct sockaddr_in6 *sin = (struct sockaddr_in6 *)ifa->ifa_addr;
      inet_ntop(fam, &sin->sin6_addr, addr, sizeof(addr));
      scope = sin->sin6_scope_id;
      if (ifa->ifa_netmask) {
        struct sockaddr_in6 *m = (struct sockaddr_in6 *)ifa->ifa_netmask;
        inet_ntop(fam, &m->sin6_addr, mask, sizeof(mask));
        mp = (const unsigned char *)&m->sin6_addr;
        mlen = 16;
      }
    }
    if (mp) {
      for (size_t i = 0; i < mlen; i++) {
        unsigned char c = mp[i];
        while (c) { prefix += c & 1; c >>= 1; }
      }
    }
    if (used + 512 >= sizeof(buf))
      break;
    used += (size_t)snprintf(
        buf + used, sizeof(buf) - used,
        "%s{\"name\":\"%s\",\"family\":%d,\"address\":\"%s\","
        "\"netmask\":\"%s\",\"prefix_len\":%d,\"broadcast\":%s%s%s,"
        "\"scope_id\":%u}",
        first ? "" : ",", ifa->ifa_name, fam, addr, mask, prefix,
        bcast[0] ? "\"" : "null", bcast, bcast[0] ? "\"" : "", scope);
    first = 0;
  }
  if (used + 2 < sizeof(buf))
    used += (size_t)snprintf(buf + used, sizeof(buf) - used, "]");
  freeifaddrs(list);
  CAMLreturn(caml_copy_string(buf));
}

/* if_nametoindex for IPv6 scope zones; 0 = no such interface. */
#include <net/if.h>
#include <caml/memory.h>
CAMLprim value sa_if_nametoindex(value name) {
  CAMLparam1(name);
  unsigned idx = if_nametoindex(String_val(name));
  CAMLreturn(Val_int((int)idx));
}

/* CLOCK_MONOTONIC ns for sa_time_instant_ns. */
#include <time.h>
#include <stdint.h>
CAMLprim value sa_monotonic_ns(value unit) {
  CAMLparam1(unit);
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  int64_t ns = (int64_t)ts.tv_sec * 1000000000LL + ts.tv_nsec;
  CAMLreturn(caml_copy_int64(ns));
}
