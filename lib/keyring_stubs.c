/* sa_keyring interpreter helpers: dlopen libsecret-1, mirroring
 * sci src/runtime/sa_crypto_keyring.zig.  The ASM backend cannot
 * dlopen (static syscall-only) and keeps the honest probe surface;
 * this stub gives the interpreter the real secret_password_*_sync
 * path when libsecret is present, ERR_UNSUPPORTED (8) when absent.
 *
 * SA_KEYRING_LIB overrides the library path.  It exists so tests can
 * point at a fake libsecret fixture instead of a real keyring; the
 * default is exactly sci's "libsecret-1.so.0".  Like LD_PRELOAD it
 * is only ever read from the process owner's own environment.
 *
 * Status codes match sci sa_crypto.zig: OK 0, ERR_NOT_FOUND 3,
 * ERR_NOMEM 5, ERR_IO 6, ERR_UNSUPPORTED 8.  Argument validation
 * (ERR_INVALID 1, truncation 9) stays in OCaml, in sci's order.
 */

#include <dlfcn.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

typedef struct {
  unsigned int domain;
  int code;
  const char *message;
} GError;

typedef struct {
  const char *name;
  int type_;
} SecretSchemaAttr;

typedef struct {
  const char *name;
  int flags;
  SecretSchemaAttr attributes[32];
  int reserved;
  void *r1, *r2, *r3, *r4, *r5, *r6, *r7;
} SecretSchema;

static SecretSchema keyring_schema = {
  "org.sa.std.Keyring",
  2, /* SECRET_SCHEMA_DONT_MATCH_NAME */
  { { "key", 0 } },
  0,
  NULL, NULL, NULL, NULL, NULL, NULL, NULL
};

typedef int (*FnStoreSync)(const SecretSchema *, const char *,
                           const char *, const char *, void *,
                           GError **, ...);
typedef char *(*FnLookupSync)(const SecretSchema *, void *,
                              GError **, ...);
typedef int (*FnClearSync)(const SecretSchema *, void *,
                           GError **, ...);
typedef void (*FnErrorFree)(GError *);
typedef void (*FnFree)(void *);

static void *secret_handle = NULL;
static char *loaded_path = NULL;
static int secret_ready = 0;
static FnStoreSync store_fn = NULL;
static FnLookupSync lookup_fn = NULL;
static FnClearSync clear_fn = NULL;
static FnErrorFree error_free_fn = NULL;
static FnFree g_free_fn = NULL;

static int ensure_secret(void)
{
  const char *path = getenv("SA_KEYRING_LIB");
  void *handle, *glib;
  if (!path || !*path)
    path = "libsecret-1.so.0";
  if (loaded_path && strcmp(loaded_path, path) == 0)
    return secret_ready;
  /* Path changed (test fixture injection): drop the old handle. */
  if (secret_handle)
    dlclose(secret_handle);
  secret_handle = NULL;
  secret_ready = 0;
  free(loaded_path);
  loaded_path = strdup(path);
  if (!loaded_path)
    return 0;
  handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (!handle)
    return 0;
  store_fn = (FnStoreSync)dlsym(handle, "secret_password_store_sync");
  lookup_fn = (FnLookupSync)dlsym(handle, "secret_password_lookup_sync");
  clear_fn = (FnClearSync)dlsym(handle, "secret_password_clear_sync");
  /* g_error_free / g_free live in libglib, a hard dependency of
   * libsecret; dlsym on the libsecret handle searches its dependency
   * tree, and an explicit glib handle is the fallback (as in sci). */
  error_free_fn = (FnErrorFree)dlsym(handle, "g_error_free");
  g_free_fn = (FnFree)dlsym(handle, "g_free");
  if (!error_free_fn || !g_free_fn) {
    glib = dlopen("libglib-2.0.so.0", RTLD_NOW | RTLD_LOCAL);
    if (glib) {
      if (!error_free_fn)
        error_free_fn = (FnErrorFree)dlsym(glib, "g_error_free");
      if (!g_free_fn)
        g_free_fn = (FnFree)dlsym(glib, "g_free");
    }
  }
  if (!store_fn || !lookup_fn || !clear_fn || !error_free_fn || !g_free_fn) {
    dlclose(handle);
    return 0;
  }
  secret_handle = handle;
  secret_ready = 1;
  return 1;
}

CAMLprim value sa_keyring_available_c(value unit)
{
  (void)unit;
  return Val_int(ensure_secret() ? 1 : 0);
}

/* collection, key, secret -> status.  Collection "default" mapping
 * and validation happen in OCaml. */
CAMLprim value sa_keyring_set_c(value collection, value key, value secret)
{
  CAMLparam3(collection, key, secret);
  GError *err = NULL;
  int ok;
  if (!ensure_secret())
    CAMLreturn(Val_int(8));
  ok = store_fn(&keyring_schema, String_val(collection),
                String_val(key), String_val(secret), NULL, &err,
                "key", String_val(key), (void *)NULL);
  if (err) {
    error_free_fn(err);
    CAMLreturn(Val_int(6));
  }
  CAMLreturn(Val_int(ok ? 0 : 6));
}

/* key -> (status, secret-or-empty).  Truncation is OCaml-side. */
CAMLprim value sa_keyring_get_c(value key)
{
  CAMLparam1(key);
  CAMLlocal2(pair, text);
  GError *err = NULL;
  char *found;
  pair = caml_alloc_tuple(2);
  if (!ensure_secret()) {
    Store_field(pair, 0, Val_int(8));
    Store_field(pair, 1, caml_copy_string(""));
    CAMLreturn(pair);
  }
  found = lookup_fn(&keyring_schema, NULL, &err,
                    "key", String_val(key), (void *)NULL);
  if (err) {
    error_free_fn(err);
    Store_field(pair, 0, Val_int(6));
    Store_field(pair, 1, caml_copy_string(""));
    CAMLreturn(pair);
  }
  if (!found) {
    Store_field(pair, 0, Val_int(3));
    Store_field(pair, 1, caml_copy_string(""));
    CAMLreturn(pair);
  }
  text = caml_copy_string(found);
  g_free_fn(found);
  Store_field(pair, 0, Val_int(0));
  Store_field(pair, 1, text);
  CAMLreturn(pair);
}

CAMLprim value sa_keyring_remove_c(value key)
{
  CAMLparam1(key);
  GError *err = NULL;
  int ok;
  if (!ensure_secret())
    CAMLreturn(Val_int(8));
  ok = clear_fn(&keyring_schema, NULL, &err,
                "key", String_val(key), (void *)NULL);
  if (err) {
    error_free_fn(err);
    CAMLreturn(Val_int(6));
  }
  CAMLreturn(Val_int(ok ? 0 : 3));
}
