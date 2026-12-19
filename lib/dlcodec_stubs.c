/* sa_dlcodec_* interpreter helpers: callback-free streaming brotli /
 * zstd decoder handles for sqrequest's sq_decode_dl (relay 68783).
 *
 * The OCaml caller keeps the pump loop (read_fn / write_fn and their
 * exception semantics); this layer only turns compressed chunks into
 * decompressed chunks.  Libraries are dlopened lazily, exactly like
 * the native sq_stubs.c: libbrotlidec.so.1 / libzstd.so.1, no
 * DT_NEEDED, RTLD_NOW|RTLD_LOCAL.  SA_DLCODEC_BROTLI_LIB /
 * SA_DLCODEC_ZSTD_LIB override the path (test fixture injection,
 * same precedent as SA_KEYRING_LIB; read from the process owner's
 * own environment only).
 *
 * Status codes (shared with the ASM dynamic/static surfaces):
 *   0 OK / NEED_INPUT   1 MORE_OUTPUT    2 FRAME_END
 *   3 LIB_MISSING       4 DECODE_ERROR   5 TRUNCATED
 *   6 INVALID           7 SYMBOL_MISSING 8 CREATE_FAILED
 *   9 NOMEM            10 BUFFER_TOO_SMALL (error text only)
 * LIB_MISSING is deliberately distinguishable: it is the only open
 * failure where the frontend may fall back to a system decoder
 * subprocess.  Decode errors never fall back.
 *
 * Handles are multi-instance and independent; the loader cache is
 * mutex-protected and decode runs with the OCaml runtime released,
 * so concurrent decoder threads do not serialise on a global lock.
 * One handle must still be driven by one owner at a time.
 */

#include <dlfcn.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#define DLC_OK 0
#define DLC_MORE_OUTPUT 1
#define DLC_FRAME_END 2
#define DLC_LIB_MISSING 3
#define DLC_DECODE_ERROR 4
#define DLC_TRUNCATED 5
#define DLC_INVALID 6
#define DLC_SYMBOL_MISSING 7
#define DLC_CREATE_FAILED 8
#define DLC_NOMEM 9

#define KIND_BR 1
#define KIND_ZSTD 2

/* Brotli */
typedef void *(*BrCreate)(void *, void *, void *);
typedef void (*BrDestroy)(void *);
typedef int (*BrDecompress)(void *, size_t *, const unsigned char **,
                            size_t *, unsigned char **, size_t *);
/* Zstd */
typedef struct { const void *src; size_t size; size_t pos; } ZIn;
typedef struct { void *dst; size_t size; size_t pos; } ZOut;
typedef void *(*ZCreate)(void);
typedef size_t (*ZFree)(void *);
typedef size_t (*ZDecompress)(void *, ZOut *, ZIn *);
typedef unsigned (*ZIsError)(size_t);
typedef const char *(*ZErrorName)(size_t);

typedef struct {
  const char *env_name;
  const char *default_path;
  char *loaded_path;
  int status; /* 0 untried, DLC_OK ready, else failure status */
  void *create_fn;
  void *destroy_fn;
  void *decompress_fn;
  void *is_error_fn;   /* zstd only */
  void *error_name_fn; /* zstd only, may be NULL */
} Loader;

static Loader loaders[3] = {
  { NULL, NULL, NULL, 0, NULL, NULL, NULL, NULL, NULL },
  { "SA_DLCODEC_BROTLI_LIB", "libbrotlidec.so.1", NULL, 0,
    NULL, NULL, NULL, NULL, NULL },
  { "SA_DLCODEC_ZSTD_LIB", "libzstd.so.1", NULL, 0,
    NULL, NULL, NULL, NULL, NULL },
};

static pthread_mutex_t dlc_lock = PTHREAD_MUTEX_INITIALIZER;

/* Caller holds dlc_lock.  Returns DLC_OK / LIB_MISSING /
 * SYMBOL_MISSING.  A changed override path reloads; the old library
 * handle is intentionally leaked rather than dlclosed, because live
 * decoder instances still hold function pointers into it. */
static int ensure_loader(int kind)
{
  Loader *ld = &loaders[kind];
  const char *path = getenv(ld->env_name);
  void *handle;
  if (!path || !*path)
    path = ld->default_path;
  if (ld->loaded_path && strcmp(ld->loaded_path, path) == 0)
    return ld->status;
  free(ld->loaded_path);
  ld->loaded_path = strdup(path);
  ld->create_fn = ld->destroy_fn = ld->decompress_fn = NULL;
  ld->is_error_fn = ld->error_name_fn = NULL;
  if (!ld->loaded_path) {
    ld->status = DLC_NOMEM;
    return ld->status;
  }
  handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (!handle) {
    ld->status = DLC_LIB_MISSING;
    return ld->status;
  }
  if (kind == KIND_BR) {
    ld->create_fn = dlsym(handle, "BrotliDecoderCreateInstance");
    ld->destroy_fn = dlsym(handle, "BrotliDecoderDestroyInstance");
    ld->decompress_fn = dlsym(handle, "BrotliDecoderDecompressStream");
    if (!ld->create_fn || !ld->destroy_fn || !ld->decompress_fn) {
      ld->status = DLC_SYMBOL_MISSING;
      return ld->status;
    }
  } else {
    ld->create_fn = dlsym(handle, "ZSTD_createDCtx");
    ld->destroy_fn = dlsym(handle, "ZSTD_freeDCtx");
    ld->decompress_fn = dlsym(handle, "ZSTD_decompressStream");
    ld->is_error_fn = dlsym(handle, "ZSTD_isError");
    ld->error_name_fn = dlsym(handle, "ZSTD_getErrorName"); /* optional */
    if (!ld->create_fn || !ld->destroy_fn || !ld->decompress_fn ||
        !ld->is_error_fn) {
      ld->status = DLC_SYMBOL_MISSING;
      return ld->status;
    }
  }
  ld->status = DLC_OK;
  return ld->status;
}

typedef struct Codec {
  long id;
  int kind;
  void *dec;
  int boundary;  /* at a frame boundary (last feed hit FRAME_END) */
  int any_frame; /* at least one frame completed */
  char err[256];
  int refs;
  int removed;
  pthread_mutex_t lock;
  struct Codec *next;
} Codec;

static Codec *codecs = NULL;
static long next_id = 1;

/* Caller holds dlc_lock. */
static Codec *find_codec(long id)
{
  Codec *c;
  for (c = codecs; c; c = c->next)
    if (c->id == id)
      return c;
  return NULL;
}

static void codec_release(Codec *c)
{
  int dead;
  pthread_mutex_lock(&dlc_lock);
  c->refs--;
  dead = c->removed && c->refs == 0;
  pthread_mutex_unlock(&dlc_lock);
  if (dead) {
    pthread_mutex_destroy(&c->lock);
    free(c);
  }
}

/* kind string -> (status, handle id) */
CAMLprim value sa_dlcodec_open_c(value kind_v)
{
  CAMLparam1(kind_v);
  CAMLlocal1(pair);
  const char *kind = String_val(kind_v);
  int k = 0, status;
  void *dec = NULL;
  Codec *c = NULL;
  long id = 0;

  if (strcmp(kind, "br") == 0) k = KIND_BR;
  else if (strcmp(kind, "zstd") == 0) k = KIND_ZSTD;

  if (!k) {
    status = DLC_INVALID;
  } else {
    pthread_mutex_lock(&dlc_lock);
    status = ensure_loader(k);
    if (status == DLC_OK) {
      /* Snapshot the create fn; loader reloads only swap pointers
       * for future opens, old libraries stay mapped. */
      void *create_fn = loaders[k].create_fn;
      pthread_mutex_unlock(&dlc_lock);
      if (k == KIND_BR)
        dec = ((BrCreate)create_fn)(NULL, NULL, NULL);
      else
        dec = ((ZCreate)create_fn)();
      if (!dec) {
        status = DLC_CREATE_FAILED;
      } else {
        c = calloc(1, sizeof(Codec));
        if (!c) {
          pthread_mutex_lock(&dlc_lock);
          void *destroy_fn = loaders[k].destroy_fn;
          pthread_mutex_unlock(&dlc_lock);
          if (k == KIND_BR) ((BrDestroy)destroy_fn)(dec);
          else ((ZFree)destroy_fn)(dec);
          status = DLC_NOMEM;
        } else {
          c->kind = k;
          c->dec = dec;
          c->refs = 1; /* registry reference */
          pthread_mutex_init(&c->lock, NULL);
          pthread_mutex_lock(&dlc_lock);
          c->id = next_id++;
          c->next = codecs;
          codecs = c;
          id = c->id;
          pthread_mutex_unlock(&dlc_lock);
          status = DLC_OK;
        }
      }
    } else {
      pthread_mutex_unlock(&dlc_lock);
    }
  }

  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(status));
  Store_field(pair, 1, caml_copy_int64(id));
  CAMLreturn(pair);
}

/* Decode one chunk.  Runs without dlc_lock; caller holds c->lock.
 * Sets *in_used / *out_len to the bytes actually consumed/produced
 * even on DECODE_ERROR, so already-produced output is not lost. */
static int codec_feed(Codec *c, const unsigned char *in, size_t in_len,
                      unsigned char *out, size_t out_cap,
                      size_t *in_used, size_t *out_len)
{
  Loader *ld = &loaders[c->kind];
  void *decompress_fn, *create_fn, *destroy_fn, *is_error_fn, *error_name_fn;
  *in_used = 0;
  *out_len = 0;
  if (!c->dec)
    return DLC_INVALID;
  if (c->boundary && in_len == 0)
    return DLC_FRAME_END; /* drain probe after frame end: stay put */
  pthread_mutex_lock(&dlc_lock);
  decompress_fn = ld->decompress_fn;
  create_fn = ld->create_fn;
  destroy_fn = ld->destroy_fn;
  is_error_fn = ld->is_error_fn;
  error_name_fn = ld->error_name_fn;
  pthread_mutex_unlock(&dlc_lock);
  if (!decompress_fn)
    return DLC_INVALID;
  if (c->boundary) {
    /* Concatenated frame: brotli needs a fresh instance, a zstd
     * DCtx starts the next frame by itself. */
    c->boundary = 0;
    if (c->kind == KIND_BR) {
      ((BrDestroy)destroy_fn)(c->dec);
      c->dec = ((BrCreate)create_fn)(NULL, NULL, NULL);
      if (!c->dec)
        return DLC_CREATE_FAILED;
    }
  }
  if (c->kind == KIND_BR) {
    size_t avail_in = in_len, avail_out = out_cap;
    const unsigned char *next_in = in;
    unsigned char *next_out = out;
    int r = ((BrDecompress)decompress_fn)(c->dec, &avail_in, &next_in,
                                          &avail_out, &next_out, NULL);
    *in_used = in_len - avail_in;
    *out_len = out_cap - avail_out;
    if (r == 1) {
      c->boundary = 1;
      c->any_frame = 1;
      return DLC_FRAME_END;
    }
    if (r == 3)
      return DLC_MORE_OUTPUT;
    if (r == 2)
      return (*in_used < in_len) ? DLC_MORE_OUTPUT : DLC_OK;
    snprintf(c->err, sizeof(c->err), "brotli decode error");
    return DLC_DECODE_ERROR;
  } else {
    ZIn zin = { in, in_len, 0 };
    ZOut zout = { out, out_cap, 0 };
    size_t r = ((ZDecompress)decompress_fn)(c->dec, &zout, &zin);
    *in_used = zin.pos;
    *out_len = zout.pos;
    if (((ZIsError)is_error_fn)(r)) {
      const char *msg = error_name_fn
        ? ((ZErrorName)error_name_fn)(r) : "unknown";
      snprintf(c->err, sizeof(c->err), "%s", msg ? msg : "unknown");
      return DLC_DECODE_ERROR;
    }
    if (r == 0) {
      c->boundary = 1;
      c->any_frame = 1;
      return DLC_FRAME_END;
    }
    if (zout.pos == out_cap || zin.pos < in_len)
      return DLC_MORE_OUTPUT;
    return DLC_OK;
  }
}

/* handle, input, out_cap -> (status, in_used, output, error) */
CAMLprim value sa_dlcodec_feed_c(value handle_v, value input_v, value cap_v)
{
  CAMLparam3(handle_v, input_v, cap_v);
  CAMLlocal2(tuple, out_s);
  long id = (long)Int64_val(handle_v);
  size_t in_len = caml_string_length(input_v);
  long cap_l = Long_val(cap_v);
  Codec *c;
  unsigned char *in_buf = NULL, *out_buf = NULL;
  size_t in_used = 0, out_len = 0;
  int status;
  char err_copy[256];

  err_copy[0] = '\0';
  pthread_mutex_lock(&dlc_lock);
  c = find_codec(id);
  if (c) c->refs++;
  pthread_mutex_unlock(&dlc_lock);
  if (!c || cap_l <= 0 || cap_l > (16L << 20)) {
    if (c) codec_release(c);
    tuple = caml_alloc_tuple(4);
    Store_field(tuple, 0, Val_int(DLC_INVALID));
    Store_field(tuple, 1, Val_int(0));
    Store_field(tuple, 2, caml_copy_string(""));
    Store_field(tuple, 3, caml_copy_string(""));
    CAMLreturn(tuple);
  }
  if (in_len > 0) {
    in_buf = malloc(in_len);
    if (in_buf) memcpy(in_buf, String_val(input_v), in_len);
  }
  out_buf = malloc((size_t)cap_l);
  if ((in_len > 0 && !in_buf) || !out_buf) {
    free(in_buf);
    free(out_buf);
    codec_release(c);
    tuple = caml_alloc_tuple(4);
    Store_field(tuple, 0, Val_int(DLC_NOMEM));
    Store_field(tuple, 1, Val_int(0));
    Store_field(tuple, 2, caml_copy_string(""));
    Store_field(tuple, 3, caml_copy_string(""));
    CAMLreturn(tuple);
  }
  caml_release_runtime_system();
  pthread_mutex_lock(&c->lock);
  status = codec_feed(c, in_buf, in_len, out_buf, (size_t)cap_l,
                      &in_used, &out_len);
  if (status == DLC_DECODE_ERROR)
    snprintf(err_copy, sizeof(err_copy), "%s", c->err);
  pthread_mutex_unlock(&c->lock);
  caml_acquire_runtime_system();
  out_s = caml_alloc_string(out_len);
  if (out_len > 0) memcpy(Bytes_val(out_s), out_buf, out_len);
  free(in_buf);
  free(out_buf);
  codec_release(c);
  tuple = caml_alloc_tuple(4);
  Store_field(tuple, 0, Val_int(status));
  Store_field(tuple, 1, Val_int((long)in_used));
  Store_field(tuple, 2, out_s);
  Store_field(tuple, 3, caml_copy_string(err_copy));
  CAMLreturn(tuple);
}

CAMLprim value sa_dlcodec_finish_c(value handle_v)
{
  long id = (long)Int64_val(handle_v);
  Codec *c;
  int status;
  pthread_mutex_lock(&dlc_lock);
  c = find_codec(id);
  if (c) c->refs++;
  pthread_mutex_unlock(&dlc_lock);
  if (!c)
    return Val_int(DLC_INVALID);
  pthread_mutex_lock(&c->lock);
  status = (c->dec && c->any_frame && c->boundary)
    ? DLC_FRAME_END : DLC_TRUNCATED;
  pthread_mutex_unlock(&c->lock);
  codec_release(c);
  return Val_int(status);
}

/* handle -> (status, last error text) */
CAMLprim value sa_dlcodec_error_c(value handle_v)
{
  CAMLparam1(handle_v);
  CAMLlocal1(pair);
  long id = (long)Int64_val(handle_v);
  Codec *c;
  char err_copy[256];
  int status;
  err_copy[0] = '\0';
  pthread_mutex_lock(&dlc_lock);
  c = find_codec(id);
  if (c) c->refs++;
  pthread_mutex_unlock(&dlc_lock);
  if (!c) {
    status = DLC_INVALID;
  } else {
    pthread_mutex_lock(&c->lock);
    snprintf(err_copy, sizeof(err_copy), "%s", c->err);
    pthread_mutex_unlock(&c->lock);
    codec_release(c);
    status = DLC_OK;
  }
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(status));
  Store_field(pair, 1, caml_copy_string(err_copy));
  CAMLreturn(pair);
}

CAMLprim value sa_dlcodec_close_c(value handle_v)
{
  long id = (long)Int64_val(handle_v);
  Codec *c, **pp;
  void *destroy_fn = NULL;
  pthread_mutex_lock(&dlc_lock);
  c = find_codec(id);
  if (c) {
    for (pp = &codecs; *pp; pp = &(*pp)->next)
      if (*pp == c) { *pp = c->next; break; }
    c->removed = 1;
    destroy_fn = loaders[c->kind].destroy_fn;
  }
  pthread_mutex_unlock(&dlc_lock);
  if (!c)
    return Val_int(DLC_INVALID);
  pthread_mutex_lock(&c->lock);
  if (c->dec && destroy_fn) {
    if (c->kind == KIND_BR) ((BrDestroy)destroy_fn)(c->dec);
    else ((ZFree)destroy_fn)(c->dec);
  }
  c->dec = NULL;
  pthread_mutex_unlock(&c->lock);
  codec_release(c); /* drops the registry reference */
  return Val_int(DLC_OK);
}
