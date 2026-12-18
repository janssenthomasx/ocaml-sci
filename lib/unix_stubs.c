/* sa_unix_* interpreter helpers: raw waitpid status (OCaml's
 * Unix.waitpid loses the core-dump bit and has no WCONTINUED),
 * setpgid/getpgid/getsid (no OCaml bindings).
 * Convention: negative return is -errno. */

#include <errno.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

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
