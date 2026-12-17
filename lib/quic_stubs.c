/* QUIC/HTTP3 loader (QI0): dlopen ngtcp2 + ngtcp2_crypto_gnutls +
   gnutls + nghttp3, mirroring sci sa_quic loaders.  Libraries are
   loaded independently so a missing one is reported by name with the
   apt package that provides it.  SA_QUIC_LIB_DIR, when set, is
   authoritative (only that directory is searched), which lets tests
   exercise the missing-library path on machines where the distro
   packages are installed.  Only ABI-verified sonames are accepted. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>

struct libspec {
  const char *soname;
  const char *apt;
  const char *const *symbols;
  int nsymbols;
};

static const char *const ngtcp2_syms[] = {
  "ngtcp2_accept", "ngtcp2_conn_client_new_versioned", "ngtcp2_conn_del",
  "ngtcp2_conn_extend_max_offset", "ngtcp2_conn_extend_max_stream_offset",
  "ngtcp2_conn_get_expiry", "ngtcp2_conn_handle_expiry",
  "ngtcp2_conn_open_bidi_stream", "ngtcp2_conn_open_uni_stream",
  "ngtcp2_conn_read_pkt_versioned", "ngtcp2_conn_server_new_versioned",
  "ngtcp2_conn_set_tls_native_handle", "ngtcp2_conn_shutdown_stream",
  "ngtcp2_conn_shutdown_stream_read",
  "ngtcp2_conn_write_connection_close_versioned",
  "ngtcp2_conn_writev_stream_versioned",
  "ngtcp2_settings_default_versioned",
  "ngtcp2_transport_params_default_versioned",
};
static const char *const crypto_syms[] = {
  "ngtcp2_crypto_client_initial_cb", "ngtcp2_crypto_decrypt_cb",
  "ngtcp2_crypto_delete_crypto_aead_ctx_cb",
  "ngtcp2_crypto_delete_crypto_cipher_ctx_cb", "ngtcp2_crypto_encrypt_cb",
  "ngtcp2_crypto_get_path_challenge_data_cb",
  "ngtcp2_crypto_gnutls_configure_client_session",
  "ngtcp2_crypto_gnutls_configure_server_session",
  "ngtcp2_crypto_hp_mask_cb", "ngtcp2_crypto_recv_client_initial_cb",
  "ngtcp2_crypto_recv_crypto_data_cb", "ngtcp2_crypto_recv_retry_cb",
  "ngtcp2_crypto_update_key_cb", "ngtcp2_crypto_version_negotiation_cb",
};
static const char *const gnutls_syms[] = {
  "gnutls_alpn_set_protocols", "gnutls_certificate_allocate_credentials",
  "gnutls_certificate_free_credentials",
  "gnutls_certificate_set_x509_key_file",
  "gnutls_certificate_set_x509_system_trust",
  "gnutls_certificate_set_x509_trust_file", "gnutls_credentials_set",
  "gnutls_deinit", "gnutls_init", "gnutls_priority_set_direct",
  "gnutls_server_name_set", "gnutls_session_set_ptr",
  "gnutls_session_set_verify_cert",
};
static const char *const nghttp3_syms[] = {
  "nghttp3_conn_add_ack_offset", "nghttp3_conn_add_write_offset",
  "nghttp3_conn_bind_control_stream", "nghttp3_conn_bind_qpack_streams",
  "nghttp3_conn_block_stream", "nghttp3_conn_client_new_versioned",
  "nghttp3_conn_close_stream", "nghttp3_conn_del",
  "nghttp3_conn_read_stream", "nghttp3_conn_resume_stream",
  "nghttp3_conn_server_new_versioned", "nghttp3_conn_set_stream_user_data",
  "nghttp3_conn_submit_request", "nghttp3_conn_submit_response",
  "nghttp3_conn_writev_stream", "nghttp3_rcbuf_get_buf",
};

static const struct libspec libs[4] = {
  { "libngtcp2.so.9", "libngtcp2-9", ngtcp2_syms,
    (int)(sizeof(ngtcp2_syms) / sizeof(char *)) },
  { "libngtcp2_crypto_gnutls.so.2", "libngtcp2-crypto-gnutls2", crypto_syms,
    (int)(sizeof(crypto_syms) / sizeof(char *)) },
  { "libgnutls.so.30", "libgnutls30t64", gnutls_syms,
    (int)(sizeof(gnutls_syms) / sizeof(char *)) },
  { "libnghttp3.so.3", "libnghttp3-3", nghttp3_syms,
    (int)(sizeof(nghttp3_syms) / sizeof(char *)) },
};

static void *handles[4];
static int probed[4];      /* -1 unknown, 0 missing, 1 present */
static char *probed_env;   /* SA_QUIC_LIB_DIR at probe time */
static char reason_buf[512];

static void probe(void)
{
  const char *env = getenv("SA_QUIC_LIB_DIR");
  const char *key = env ? env : "";
  if (probed_env && strcmp(probed_env, key) == 0) return;
  free(probed_env);
  probed_env = strdup(key);
  reason_buf[0] = '\0';
  for (int i = 0; i < 4; i++) {
    probed[i] = 0;
    if (handles[i]) { dlclose(handles[i]); handles[i] = NULL; }
    char path[1024];
    const char *target = libs[i].soname;
    if (env && *env) {
      snprintf(path, sizeof(path), "%s/%s", env, libs[i].soname);
      target = path;
    }
    void *h = dlopen(target, RTLD_NOW | RTLD_LOCAL);
    if (!h) {
      if (!reason_buf[0])
        snprintf(reason_buf, sizeof(reason_buf),
                 "missing %s (apt install %s)", libs[i].soname, libs[i].apt);
      continue;
    }
    const char *missing = NULL;
    for (int j = 0; j < libs[i].nsymbols; j++) {
      dlerror();
      if (!dlsym(h, libs[i].symbols[j])) { missing = libs[i].symbols[j]; break; }
    }
    if (missing) {
      if (!reason_buf[0])
        snprintf(reason_buf, sizeof(reason_buf),
                 "%s missing symbol %s (apt install %s)",
                 libs[i].soname, missing, libs[i].apt);
      dlclose(h);
      continue;
    }
    handles[i] = h;
    probed[i] = 1;
  }
  if (!reason_buf[0])
    snprintf(reason_buf, sizeof(reason_buf),
             "ngtcp2 + GnuTLS crypto backend + nghttp3 are available");
}

/* Returns "ngtcp2,nghttp3,gnutls,reason" with 0/1 flags; ngtcp2 means
   both ngtcp2 and its gnutls crypto helper (sci loadNgApi grouping). */
CAMLprim value sa_quic_probe_c(value unit)
{
  CAMLparam1(unit);
  char buf[640];
  probe();
  snprintf(buf, sizeof(buf), "%d,%d,%d,%s",
           (probed[0] && probed[1]) ? 1 : 0, probed[3], probed[2],
           reason_buf);
  CAMLreturn(caml_copy_string(buf));
}

/* ---- QI1/QI2 protocol machine -------------------------------------------
   Raw QUIC (ngtcp2 + GnuTLS crypto backend) and HTTP/3 (nghttp3),
   mirroring sci sa_quic semantics: non-blocking caller-pumped polls,
   server endpoint owns one UDP socket and demultiplexes accepted
   connections by connection ID, HTTP/3 sessions bind to a QUIC
   connection.  Handles are registry indices (never raw pointers), so
   bogus handles report -22 instead of dereferencing garbage.
   Error codes follow sci: 0 ok, -1 unsupported (library missing),
   -5 io, -11 again, -12 no memory, -22 invalid argument, 9 truncated. */
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <poll.h>
#include <stdint.h>
#include <sys/random.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>
#include <caml/custom.h>

#define E_UNSUPPORTED (-1)
#define E_IO (-5)
#define E_AGAIN (-11)
#define E_NOMEM (-12)
#define E_INVAL (-22)
#define E_TRUNC 9

typedef struct { size_t datalen; unsigned char data[20]; } ng_cid;
typedef struct { unsigned char *base; size_t len; } ng_vec;
typedef struct { struct sockaddr *addr; size_t addrlen; } ng_addr;
typedef struct { ng_addr local, remote; void *user_data; } ng_path;
typedef struct { unsigned char ecn; unsigned char pad[7]; } ng_pktinfo;
typedef struct { uint32_t type; uint32_t pad; uint64_t error_code;
                 uint64_t frame_type; const unsigned char *reason;
                 size_t reasonlen; } ng_close_error;
typedef struct ng_crypto_ref { void *(*get_conn)(void *); void *user_data; } ng_crypto_ref;
typedef struct { ng_cid dcid, scid; ng_vec token; unsigned char mid[24];
                 uint32_t version; unsigned char type; unsigned char pad[3]; } ng_pkthd;

struct api {
  void *loaded[4];
  int (*conn_client_new)(void **, const ng_cid *, const ng_cid *, const ng_path *,
                         uint32_t, int, const void *, int, const void *, int,
                         const void *, const void *, void *);
  int (*conn_server_new)(void **, const ng_cid *, const ng_cid *, const ng_path *,
                         uint32_t, int, const void *, int, const void *, int,
                         const void *, const void *, void *);
  void (*conn_del)(void *);
  int (*conn_read_pkt)(void *, const ng_path *, int, const ng_pktinfo *,
                       const unsigned char *, size_t, uint64_t);
  int64_t (*conn_writev_stream)(void *, ng_path *, int, ng_pktinfo *,
                                unsigned char *, size_t, int64_t *, uint32_t,
                                int64_t, const ng_vec *, size_t, uint64_t);
  int64_t (*conn_write_close)(void *, ng_path *, int, ng_pktinfo *,
                              unsigned char *, size_t, const ng_close_error *,
                              uint64_t);
  int (*open_bidi)(void *, int64_t *, void *);
  int (*open_uni)(void *, int64_t *, void *);
  uint64_t (*get_expiry)(void *);
  int (*handle_expiry)(void *, uint64_t);
  void (*set_tls_handle)(void *, void *);
  void (*extend_stream_off)(void *, int64_t, uint64_t);
  void (*extend_off)(void *, uint64_t);
  int (*shutdown_read)(void *, int64_t, uint64_t);
  int (*shutdown_stream)(void *, int64_t, uint64_t);
  int (*accept_pkt)(ng_pkthd *, const unsigned char *, size_t);
  void (*settings_default)(int, void *);
  void (*tp_default)(int, void *);
  int (*crypto_conf_client)(void *);
  int (*crypto_conf_server)(void *);
  void *cb_client_initial, *cb_recv_client_initial, *cb_recv_crypto,
       *cb_recv_retry, *cb_encrypt, *cb_decrypt, *cb_hp_mask, *cb_update_key,
       *cb_del_aead, *cb_del_cipher, *cb_path_chal, *cb_version_neg;
  int (*gnu_init)(void **, int);
  void (*gnu_deinit)(void *);
  int (*gnu_cred_alloc)(void **);
  void (*gnu_cred_free)(void *);
  int (*gnu_system_trust)(void *);
  int (*gnu_trust_file)(void *, const char *, int);
  int (*gnu_key_file)(void *, const char *, const char *, int);
  int (*gnu_priority)(void *, const char *, const char **);
  int (*gnu_cred_set)(void *, int, void *);
  int (*gnu_alpn)(void *, const void *, unsigned, unsigned);
  int (*gnu_sni)(void *, int, const void *, size_t);
  void (*gnu_set_ptr)(void *, void *);
  void (*gnu_verify)(void *, const char *, unsigned);
  int (*h3_client_new)(void **, int, const void *, int, const void *,
                       const void *, void *);
  int (*h3_server_new)(void **, int, const void *, int, const void *,
                       const void *, void *);
  void (*h3_del)(void *);
  int (*h3_bind_ctrl)(void *, int64_t);
  int (*h3_bind_qpack)(void *, int64_t, int64_t);
  int64_t (*h3_read_stream)(void *, int64_t, const unsigned char *, size_t, int);
  int64_t (*h3_writev)(void *, int64_t *, int *, ng_vec *, size_t);
  int (*h3_add_write_off)(void *, int64_t, size_t);
  int (*h3_add_ack_off)(void *, int64_t, uint64_t);
  int (*h3_submit_req)(void *, int64_t, const void *, size_t, const void *, void *);
  int (*h3_submit_resp)(void *, int64_t, const void *, size_t, const void *);
  int (*h3_close_stream)(void *, int64_t, uint64_t);
  int (*h3_resume)(void *, int64_t);
  int (*h3_block)(void *, int64_t);
  int (*h3_set_ud)(void *, int64_t, void *);
  ng_vec (*h3_rcbuf_buf)(const void *);
};
static struct api A;
static int api_ready;

static void *sym(int lib, const char *name) { return dlsym(handles[lib], name); }

static int ensure_api(void)
{
  probe();
  if (!(probed[0] && probed[1] && probed[2] && probed[3])) return 0;
  if (api_ready && A.loaded[0] == handles[0] && A.loaded[1] == handles[1] &&
      A.loaded[2] == handles[2] && A.loaded[3] == handles[3]) return 1;
  memset(&A, 0, sizeof(A));
  for (int i = 0; i < 4; i++) A.loaded[i] = handles[i];
#define S(field, lib, name) A.field = sym(lib, name); if (!A.field) return 0
  S(conn_client_new, 0, "ngtcp2_conn_client_new_versioned");
  S(conn_server_new, 0, "ngtcp2_conn_server_new_versioned");
  S(conn_del, 0, "ngtcp2_conn_del");
  S(conn_read_pkt, 0, "ngtcp2_conn_read_pkt_versioned");
  S(conn_writev_stream, 0, "ngtcp2_conn_writev_stream_versioned");
  S(conn_write_close, 0, "ngtcp2_conn_write_connection_close_versioned");
  S(open_bidi, 0, "ngtcp2_conn_open_bidi_stream");
  S(open_uni, 0, "ngtcp2_conn_open_uni_stream");
  S(get_expiry, 0, "ngtcp2_conn_get_expiry");
  S(handle_expiry, 0, "ngtcp2_conn_handle_expiry");
  S(set_tls_handle, 0, "ngtcp2_conn_set_tls_native_handle");
  S(extend_stream_off, 0, "ngtcp2_conn_extend_max_stream_offset");
  S(extend_off, 0, "ngtcp2_conn_extend_max_offset");
  S(shutdown_read, 0, "ngtcp2_conn_shutdown_stream_read");
  S(shutdown_stream, 0, "ngtcp2_conn_shutdown_stream");
  S(accept_pkt, 0, "ngtcp2_accept");
  S(settings_default, 0, "ngtcp2_settings_default_versioned");
  S(tp_default, 0, "ngtcp2_transport_params_default_versioned");
  S(crypto_conf_client, 1, "ngtcp2_crypto_gnutls_configure_client_session");
  S(crypto_conf_server, 1, "ngtcp2_crypto_gnutls_configure_server_session");
  S(cb_client_initial, 1, "ngtcp2_crypto_client_initial_cb");
  S(cb_recv_client_initial, 1, "ngtcp2_crypto_recv_client_initial_cb");
  S(cb_recv_crypto, 1, "ngtcp2_crypto_recv_crypto_data_cb");
  S(cb_recv_retry, 1, "ngtcp2_crypto_recv_retry_cb");
  S(cb_encrypt, 1, "ngtcp2_crypto_encrypt_cb");
  S(cb_decrypt, 1, "ngtcp2_crypto_decrypt_cb");
  S(cb_hp_mask, 1, "ngtcp2_crypto_hp_mask_cb");
  S(cb_update_key, 1, "ngtcp2_crypto_update_key_cb");
  S(cb_del_aead, 1, "ngtcp2_crypto_delete_crypto_aead_ctx_cb");
  S(cb_del_cipher, 1, "ngtcp2_crypto_delete_crypto_cipher_ctx_cb");
  S(cb_path_chal, 1, "ngtcp2_crypto_get_path_challenge_data_cb");
  S(cb_version_neg, 1, "ngtcp2_crypto_version_negotiation_cb");
  S(gnu_init, 2, "gnutls_init");
  S(gnu_deinit, 2, "gnutls_deinit");
  S(gnu_cred_alloc, 2, "gnutls_certificate_allocate_credentials");
  S(gnu_cred_free, 2, "gnutls_certificate_free_credentials");
  S(gnu_system_trust, 2, "gnutls_certificate_set_x509_system_trust");
  S(gnu_trust_file, 2, "gnutls_certificate_set_x509_trust_file");
  S(gnu_key_file, 2, "gnutls_certificate_set_x509_key_file");
  S(gnu_priority, 2, "gnutls_priority_set_direct");
  S(gnu_cred_set, 2, "gnutls_credentials_set");
  S(gnu_alpn, 2, "gnutls_alpn_set_protocols");
  S(gnu_sni, 2, "gnutls_server_name_set");
  S(gnu_set_ptr, 2, "gnutls_session_set_ptr");
  S(gnu_verify, 2, "gnutls_session_set_verify_cert");
  S(h3_client_new, 3, "nghttp3_conn_client_new_versioned");
  S(h3_server_new, 3, "nghttp3_conn_server_new_versioned");
  S(h3_del, 3, "nghttp3_conn_del");
  S(h3_bind_ctrl, 3, "nghttp3_conn_bind_control_stream");
  S(h3_bind_qpack, 3, "nghttp3_conn_bind_qpack_streams");
  S(h3_read_stream, 3, "nghttp3_conn_read_stream");
  S(h3_writev, 3, "nghttp3_conn_writev_stream");
  S(h3_add_write_off, 3, "nghttp3_conn_add_write_offset");
  S(h3_add_ack_off, 3, "nghttp3_conn_add_ack_offset");
  S(h3_submit_req, 3, "nghttp3_conn_submit_request");
  S(h3_submit_resp, 3, "nghttp3_conn_submit_response");
  S(h3_close_stream, 3, "nghttp3_conn_close_stream");
  S(h3_resume, 3, "nghttp3_conn_resume_stream");
  S(h3_block, 3, "nghttp3_conn_block_stream");
  S(h3_set_ud, 3, "nghttp3_conn_set_stream_user_data");
  S(h3_rcbuf_buf, 3, "nghttp3_rcbuf_get_buf");
#undef S
  api_ready = 1;
  return 1;
}

static uint64_t now_ns(void)
{
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}
static void fill_random(unsigned char *p, size_t n)
{
  while (n > 0) {
    ssize_t r = getrandom(p, n, 0);
    if (r < 0) { if (errno == EINTR) continue; _exit(111); }
    p += r; n -= (size_t)r;
  }
}

struct buf { unsigned char *p; size_t len, cap; };
static int buf_append(struct buf *b, const unsigned char *p, size_t n)
{
  if (n == 0) return 1;
  if (b->len + n > b->cap) {
    size_t nc = b->cap ? b->cap : 256;
    while (nc < b->len + n) nc *= 2;
    unsigned char *np = realloc(b->p, nc);
    if (!np) return 0;
    b->p = np; b->cap = nc;
  }
  memcpy(b->p + b->len, p, n);
  b->len += n;
  return 1;
}
static void buf_free(struct buf *b) { free(b->p); b->p = NULL; b->len = b->cap = 0; }

struct raw_stream {
  int64_t id;
  struct buf recv; size_t recv_off; int recv_fin, closed;
  struct buf send; size_t send_off; int send_fin, send_done, fin_pending;
  struct raw_stream *next;
};
struct h3_header { char *name, *value; struct h3_header *next; };
struct h3_stream {
  int64_t id;
  struct h3_header *headers;
  uint32_t status;
  struct buf body; size_t body_off; int body_fin, closed;
  unsigned char *send_body; size_t send_len, send_off;
  struct buf pending_in; int pending_fin;
  struct h3_stream *next;
};
struct h3_session {
  void *h3;
  struct quic_conn *qc;
  int is_server, bound;
  struct h3_stream *streams;
  int64_t *pending; size_t pending_len, pending_cap;
  int64_t last_error;
};
struct quic_conn {
  void *conn, *session, *cred;
  ng_crypto_ref ref;
  int fd, owns_fd, is_server;
  struct sockaddr_storage local, peer;
  socklen_t local_len, peer_len;
  unsigned char scid[8];
  char *sni_z;
  int handshake_done, closed;
  struct raw_stream *streams;
  struct h3_session *h3;
  struct listener *listener;
  int64_t handle;
};
struct listener {
  int fd;
  void *cred;
  struct sockaddr_storage local;
  socklen_t local_len;
  struct quic_conn **conns; size_t conns_len, conns_cap;
  struct quic_conn **pending; size_t pending_len, pending_cap;
};
struct endpoint { struct listener *listener; };

/* registries: handle = base + seq (seq from 1), slot freed on destroy */
#define EP_BASE 0x100000LL
#define CONN_BASE 0x200000LL
#define SESS_BASE 0x300000LL
static struct endpoint **eps; static size_t eps_len, eps_cap;
static struct quic_conn **conns; static size_t conns_len, conns_cap;
static struct h3_session **sesss; static size_t sesss_len, sesss_cap;

static int64_t reg_add(void ***arr, size_t *len, size_t *cap, void *p, int64_t base)
{
  if (*len == *cap) {
    size_t nc = *cap ? *cap * 2 : 16;
    void **na = realloc(*arr, nc * sizeof(void *));
    if (!na) return 0;
    *arr = na; *cap = nc;
  }
  (*arr)[*len] = p;
  (*len)++;
  return base + (int64_t)*len;
}
static void *reg_get(void **arr, size_t len, int64_t h, int64_t base)
{
  int64_t i = h - base - 1;
  if (i < 0 || (uint64_t)i >= len) return NULL;
  return arr[i];
}
static void reg_clear(void **arr, size_t len, int64_t h, int64_t base)
{
  int64_t i = h - base - 1;
  if (i >= 0 && (uint64_t)i < len) arr[i] = NULL;
}
static struct endpoint *ep_of(int64_t h) { return reg_get((void **)eps, eps_len, h, EP_BASE); }
static struct quic_conn *conn_of(int64_t h) { return reg_get((void **)conns, conns_len, h, CONN_BASE); }
static struct h3_session *sess_of(int64_t h) { return reg_get((void **)sesss, sesss_len, h, SESS_BASE); }

static struct raw_stream *raw_ensure(struct quic_conn *qc, int64_t id)
{
  for (struct raw_stream *s = qc->streams; s; s = s->next)
    if (s->id == id) return s;
  struct raw_stream *s = calloc(1, sizeof(*s));
  if (!s) return NULL;
  s->id = id; s->next = qc->streams; qc->streams = s;
  return s;
}
static struct raw_stream *raw_get(struct quic_conn *qc, int64_t id)
{
  for (struct raw_stream *s = qc->streams; s; s = s->next)
    if (s->id == id) return s;
  return NULL;
}
static struct h3_stream *h3_ensure(struct h3_session *ss, int64_t id)
{
  for (struct h3_stream *s = ss->streams; s; s = s->next)
    if (s->id == id) return s;
  struct h3_stream *s = calloc(1, sizeof(*s));
  if (!s) return NULL;
  s->id = id; s->next = ss->streams; ss->streams = s;
  return s;
}
static struct h3_stream *h3_get(struct h3_session *ss, int64_t id)
{
  for (struct h3_stream *s = ss->streams; s; s = s->next)
    if (s->id == id) return s;
  return NULL;
}

static ng_path conn_path(struct quic_conn *qc)
{
  ng_path p;
  p.local.addr = (struct sockaddr *)&qc->local; p.local.addrlen = qc->local_len;
  p.remote.addr = (struct sockaddr *)&qc->peer; p.remote.addrlen = qc->peer_len;
  p.user_data = NULL;
  return p;
}
static int qdebug(void);
static void send_packet(struct quic_conn *qc, const unsigned char *p, size_t n)
{
  ssize_t r;
  if (qc->owns_fd) r = sendto(qc->fd, p, n, 0, NULL, 0);
  else r = sendto(qc->fd, p, n, 0, (struct sockaddr *)&qc->peer, qc->peer_len);
  if (qdebug()) {
    struct sockaddr_in *sin = (struct sockaddr_in *)&qc->peer;
    fprintf(stderr, "send server=%d fd=%d n=%zu r=%zd errno=%d peer=%s:%d len=%d\n",
            qc->is_server, qc->fd, n, r, errno,
            inet_ntoa(sin->sin_addr), ntohs(sin->sin_port), (int)qc->peer_len);
  }
}
static void *crypto_get_conn(void *ref)
{
  ng_crypto_ref *r = ref;
  if (!r || !r->user_data) return NULL;
  return ((struct quic_conn *)r->user_data)->conn;
}
static void cb_rand(unsigned char *dest, size_t n, const void *ctx)
{ (void)ctx; fill_random(dest, n); }
static int cb_new_cid(void *conn, ng_cid *cid, unsigned char *token,
                      size_t cidlen, void *ud)
{
  (void)conn; (void)ud;
  if (!cid || cidlen > 20) return -1;
  fill_random(cid->data, cidlen);
  cid->datalen = cidlen;
  fill_random(token, 16);
  return 0;
}
static int cb_handshake(void *conn, void *ud)
{
  (void)conn;
  if (ud) ((struct quic_conn *)ud)->handshake_done = 1;
  return 0;
}
static int h3_feed(struct h3_session *ss, int64_t sid,
                   const unsigned char *data, size_t n, int fin);
static int cb_recv_stream(void *conn, uint32_t flags, int64_t sid, uint64_t off,
                          const unsigned char *data, size_t n, void *ud, void *sud)
{
  (void)off; (void)sud;
  if (!ud) return 0;
  struct quic_conn *qc = ud;
  if (qc->h3) return h3_feed(qc->h3, sid, data, n, (flags & 1) != 0);
  struct raw_stream *s = raw_ensure(qc, sid);
  if (!s) return -1;
  if (!buf_append(&s->recv, data, n)) return -1;
  if (flags & 1) s->recv_fin = 1;
  if (n > 0) { A.extend_stream_off(conn, sid, n); A.extend_off(conn, n); }
  return 0;
}
static int cb_acked(void *conn, int64_t sid, uint64_t off, uint64_t n,
                    void *ud, void *sud)
{
  (void)conn; (void)off; (void)sud;
  if (!ud) return 0;
  struct quic_conn *qc = ud;
  if (qc->h3 && qc->h3->h3) A.h3_add_ack_off(qc->h3->h3, sid, n);
  return 0;
}
static int cb_stream_close(void *conn, uint32_t flags, int64_t sid,
                           uint64_t code, void *ud, void *sud)
{
  (void)conn; (void)flags; (void)sud;
  if (!ud) return 0;
  struct quic_conn *qc = ud;
  struct raw_stream *s = raw_get(qc, sid);
  if (s) s->closed = 1;
  if (qc->h3) {
    struct h3_stream *hs = h3_get(qc->h3, sid);
    if (hs) hs->closed = 1;
    if (qc->h3->h3) A.h3_close_stream(qc->h3->h3, sid, code);
  }
  return 0;
}
/* ngtcp2_callbacks V1 slot indices (C-probe verified in sci) */
static void make_callbacks(void **cbs, struct quic_conn *qc)
{
  memset(cbs, 0, 40 * sizeof(void *));
  cbs[qc->is_server ? 1 : 0] = qc->is_server ? A.cb_recv_client_initial
                                             : A.cb_client_initial;
  cbs[2] = A.cb_recv_crypto;
  cbs[13] = A.cb_recv_retry;
  cbs[5] = A.cb_encrypt;
  cbs[6] = A.cb_decrypt;
  cbs[7] = A.cb_hp_mask;
  cbs[19] = A.cb_update_key;
  cbs[29] = A.cb_del_aead;
  cbs[30] = A.cb_del_cipher;
  cbs[34] = A.cb_path_chal;
  cbs[36] = A.cb_version_neg;
  cbs[3] = (void *)cb_handshake;
  cbs[8] = (void *)cb_recv_stream;
  cbs[9] = (void *)cb_acked;
  cbs[11] = (void *)cb_stream_close;
  cbs[16] = (void *)cb_rand;
  cbs[17] = (void *)cb_new_cid;
}
static void build_settings(unsigned char *b, uint64_t ts)
{
  memset(b, 0, 184);
  A.settings_default(1, b);
  memcpy(b + 48, &ts, 8);
}
static void tp_field(unsigned char *b, size_t off, uint64_t v)
{ memcpy(b + off, &v, 8); }
static void build_tp(unsigned char *b, const ng_cid *orig)
{
  memset(b, 0, 344);
  A.tp_default(1, b);
  tp_field(b, 192, 1048576);
  tp_field(b, 200, 1048576);
  tp_field(b, 208, 262144);
  tp_field(b, 216, 4194304);
  tp_field(b, 224, 100);
  tp_field(b, 232, 100);
  tp_field(b, 240, 30000000000ull);
  tp_field(b, 256, 4);
  if (orig) {
    uint64_t dl = orig->datalen;
    memcpy(b + 96, &dl, 8);
    memcpy(b + 104, orig->data, 20);
  }
}

static void h3_maybe_bind(struct h3_session *ss)
{
  if (ss->bound || !ss->qc || !ss->qc->handshake_done || !ss->h3) return;
  int64_t ctrl = -1, enc = -1, dec = -1;
  if (A.open_uni(ss->qc->conn, &ctrl, NULL) != 0) return;
  if (A.open_uni(ss->qc->conn, &enc, NULL) != 0) return;
  if (A.open_uni(ss->qc->conn, &dec, NULL) != 0) return;
  if (A.h3_bind_ctrl(ss->h3, ctrl) != 0) return;
  if (A.h3_bind_qpack(ss->h3, enc, dec) != 0) return;
  ss->bound = 1;
}
static int h3_feed(struct h3_session *ss, int64_t sid,
                   const unsigned char *data, size_t n, int fin)
{
  if (!ss->h3 || !ss->qc) return -1;
  struct h3_stream *st = h3_ensure(ss, sid);
  if (!st) return -1;
  const unsigned char *input = data;
  size_t input_len = n;
  int input_fin = fin;
  if (st->pending_in.len > 0) {
    if (!buf_append(&st->pending_in, data, n)) return -1;
    if (fin) st->pending_fin = 1;
    input = st->pending_in.p; input_len = st->pending_in.len;
    input_fin = st->pending_fin;
  }
  int64_t consumed = A.h3_read_stream(ss->h3, sid, input, input_len,
                                      input_fin ? 1 : 0);
  if (consumed < 0) { ss->last_error = consumed; return 0; }
  size_t used = (size_t)consumed;
  if (used > 0) {
    A.extend_stream_off(ss->qc->conn, sid, used);
    A.extend_off(ss->qc->conn, used);
  }
  if (used < input_len) {
    if (st->pending_in.len == 0) {
      if (!buf_append(&st->pending_in, input + used, input_len - used))
        return -1;
      st->pending_fin = input_fin;
    } else {
      size_t rest = st->pending_in.len - used;
      memmove(st->pending_in.p, st->pending_in.p + used, rest);
      st->pending_in.len = rest;
    }
  } else {
    st->pending_in.len = 0;
    st->pending_fin = 0;
  }
  return 0;
}
static void h3_retry_pending(struct h3_session *ss)
{
  for (struct h3_stream *st = ss->streams; st; st = st->next)
    if (st->pending_in.len > 0) h3_feed(ss, st->id, NULL, 0, 0);
}
#define H3_BLOCKED (-2000000002LL)
static int64_t h3_write_step(struct h3_session *ss, ng_path *path,
                             ng_pktinfo *pi, unsigned char *buf, size_t buflen,
                             int64_t *wd_out)
{
  if (!ss->h3 || !ss->qc) return -1;
  h3_retry_pending(ss);
  for (int iter = 0; iter < 64; iter++) {
    int64_t sid = -1;
    int fin = 0;
    ng_vec vecs[4];
    int64_t nvec = A.h3_writev(ss->h3, &sid, &fin, vecs, 4);
    if (nvec <= 0) {
      if (nvec < 0) ss->last_error = nvec;
      return H3_BLOCKED;
    }
    uint32_t flags = 0x01;
    if (fin == 1) flags |= 0x02;
    int64_t wd = 0;
    int64_t nw = A.conn_writev_stream(ss->qc->conn, path, 1, pi, buf, buflen,
                                      &wd, flags, sid, vecs, (size_t)nvec,
                                      now_ns());
    if (nw == -240) {
      if (wd > 0) A.h3_add_write_off(ss->h3, sid, (size_t)wd);
      continue;
    }
    if (nw < 0) return nw;
    if (wd > 0) A.h3_add_write_off(ss->h3, sid, (size_t)wd);
    if (nw == 0) return H3_BLOCKED;
    *wd_out = wd;
    return nw;
  }
  return H3_BLOCKED;
}
static int qdebug(void){static int d=-1;if(d<0)d=getenv("SA_QUIC_DEBUG")?1:0;return d;}
static void flush_writes(struct quic_conn *qc)
{
  if (!qc->conn) return;
  unsigned char buf[1452];
  for (int guard = 0; guard < 512; guard++) {
    ng_path p = conn_path(qc);
    ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
    int64_t wd = 0, nw;
    if (qc->h3) {
      nw = h3_write_step(qc->h3, &p, &pi, buf, sizeof(buf), &wd);
      if (nw == H3_BLOCKED)
        nw = A.conn_writev_stream(qc->conn, &p, 1, &pi, buf, sizeof(buf),
                                  &wd, 0, -1, NULL, 0, now_ns());
      else if (nw < 0) break;
    } else {
      int64_t sid = -1;
      struct raw_stream *target = NULL, *cont = NULL;
      for (struct raw_stream *s = qc->streams; s; s = s->next)
        if (s->fin_pending) { cont = s; break; }
      ng_vec datav; datav.base = NULL; datav.len = 0;
      const ng_vec *datav_ptr = NULL;
      size_t datav_cnt = 0, offered = 0;
      uint32_t flags = 0x01;
      if (!cont) {
        for (struct raw_stream *s = qc->streams; s; s = s->next) {
          if (s->send_done) continue;
          size_t rem = s->send.len - s->send_off;
          if (rem > 0) {
            sid = s->id; target = s;
            datav.base = s->send.p + s->send_off; datav.len = rem;
            datav_ptr = &datav; datav_cnt = 1; offered = rem;
            if (s->send_fin) flags |= 0x02;
            break;
          } else if (s->send_fin && !s->fin_pending) {
            sid = s->id; target = s;
            datav.base = NULL; datav.len = 0;
            datav_ptr = &datav; datav_cnt = 1;
            flags = 0x02;
            break;
          }
        }
      }
      nw = A.conn_writev_stream(qc->conn, &p, 1, &pi, buf, sizeof(buf), &wd,
                                flags, sid, datav_ptr, datav_cnt, now_ns());
      if (nw == -240) {
        if (target) {
          if (wd > 0) target->send_off += (size_t)wd;
          if ((flags & 0x02) && wd >= (int64_t)offered)
            target->fin_pending = 1;
        }
        continue;
      }
      if (nw > 0) {
        if (cont) { cont->fin_pending = 0; cont->send_done = 1; }
        else if (target) {
          if (wd > 0) target->send_off += (size_t)wd;
          if ((flags & 0x02) && target->send_off >= target->send.len)
            target->send_done = 1;
        }
      }
    }
    if (qdebug()) fprintf(stderr,"flush server=%d nw=%lld wd=%lld\n",qc->is_server,(long long)nw,(long long)wd);
    if (nw <= 0) break;
    send_packet(qc, buf, (size_t)nw);
  }
}
static void drive_timers(struct quic_conn *qc)
{
  if (qc->conn) {
    uint64_t now = now_ns();
    if (A.get_expiry(qc->conn) <= now) A.handle_expiry(qc->conn, now);
  }
  if (qc->h3) h3_maybe_bind(qc->h3);
  flush_writes(qc);
}

/* nghttp3 callbacks (slot indices verified in sci) */
static int h3cb_acked(void *c, int64_t sid, uint64_t n, void *ud, void *sud)
{ (void)c; (void)sid; (void)n; (void)ud; (void)sud; return 0; }
static int h3cb_close(void *c, int64_t sid, uint64_t code, void *ud, void *sud)
{
  (void)c; (void)code; (void)sud;
  if (!ud) return 0;
  struct h3_stream *st = h3_get(ud, sid);
  if (st) st->closed = 1;
  return 0;
}
static int h3cb_data(void *c, int64_t sid, const unsigned char *data,
                     size_t n, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return 0;
  struct h3_stream *st = h3_ensure(ud, sid);
  if (!st || !buf_append(&st->body, data, n)) return -1;
  return 0;
}
static int h3cb_begin(void *c, int64_t sid, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return 0;
  return h3_ensure(ud, sid) ? 0 : -1;
}
static char *dup_range(const unsigned char *p, size_t n)
{
  char *s = malloc(n + 1);
  if (!s) return NULL;
  if (n) memcpy(s, p, n);
  s[n] = 0;
  return s;
}
static int h3cb_header(void *c, int64_t sid, int32_t token, const void *name,
                       const void *value, unsigned char flags, void *ud,
                       void *sud)
{
  (void)c; (void)token; (void)flags; (void)sud;
  if (!ud) return 0;
  struct h3_stream *st = h3_ensure(ud, sid);
  if (!st) return -1;
  ng_vec nb = A.h3_rcbuf_buf(name);
  ng_vec vb = A.h3_rcbuf_buf(value);
  if ((nb.len && !nb.base) || (vb.len && !vb.base)) return -1;
  struct h3_header *h = calloc(1, sizeof(*h));
  if (!h) return -1;
  h->name = dup_range(nb.base, nb.len);
  h->value = dup_range(vb.base, vb.len);
  if (!h->name || !h->value) { free(h->name); free(h->value); free(h); return -1; }
  /* keep arrival order */
  struct h3_header **tail = &st->headers;
  while (*tail) tail = &(*tail)->next;
  *tail = h;
  if (strcmp(h->name, ":status") == 0)
    st->status = (uint32_t)strtoul(h->value, NULL, 10);
  return 0;
}
static int h3cb_end_headers(void *c, int64_t sid, int fin, void *ud, void *sud)
{
  (void)c; (void)fin; (void)sud;
  if (!ud) return 0;
  struct h3_session *ss = ud;
  if (!h3_ensure(ss, sid)) return -1;
  if (ss->is_server) {
    if (ss->pending_len == ss->pending_cap) {
      size_t nc = ss->pending_cap ? ss->pending_cap * 2 : 8;
      int64_t *np = realloc(ss->pending, nc * sizeof(int64_t));
      if (!np) return -1;
      ss->pending = np; ss->pending_cap = nc;
    }
    ss->pending[ss->pending_len++] = sid;
  }
  return 0;
}
static int h3cb_end_stream(void *c, int64_t sid, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return 0;
  struct h3_stream *st = h3_get(ud, sid);
  if (st) st->body_fin = 1;
  return 0;
}
static int h3cb_stop(void *c, int64_t sid, uint64_t code, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return 0;
  struct h3_session *ss = ud;
  if (!ss->qc) return -1;
  A.shutdown_read(ss->qc->conn, sid, code);
  return 0;
}
static int h3cb_reset(void *c, int64_t sid, uint64_t code, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return 0;
  struct h3_session *ss = ud;
  if (!ss->qc) return -1;
  A.shutdown_stream(ss->qc->conn, sid, code);
  return 0;
}
static int64_t h3_read_data(void *c, int64_t sid, ng_vec *vecs, size_t veccnt,
                            uint32_t *pflags, void *ud, void *sud)
{
  (void)c; (void)sud;
  if (!ud) return -1;
  struct h3_stream *st = h3_get(ud, sid);
  if (!st) { *pflags = 1; return 0; }
  if (veccnt == 0) return 0;
  size_t rem = st->send_len - st->send_off;
  if (rem == 0) { *pflags = 1; return 0; }
  vecs[0].base = st->send_body + st->send_off;
  vecs[0].len = rem;
  st->send_off += rem;
  return 1;
}
static void make_h3_callbacks(void **cbs)
{
  memset(cbs, 0, 14 * sizeof(void *));
  cbs[0] = (void *)h3cb_acked;
  cbs[1] = (void *)h3cb_close;
  cbs[2] = (void *)h3cb_data;
  cbs[4] = (void *)h3cb_begin;
  cbs[5] = (void *)h3cb_header;
  cbs[6] = (void *)h3cb_end_headers;
  cbs[10] = (void *)h3cb_stop;
  cbs[11] = (void *)h3cb_end_stream;
  cbs[12] = (void *)h3cb_reset;
}

#define GTLS_PRIORITY "NORMAL:-VERS-ALL:+VERS-TLS1.3:-CIPHER-ALL:+AES-128-GCM:+AES-256-GCM:+CHACHA20-POLY1305:+AES-128-CCM:-GROUP-ALL:+GROUP-SECP256R1:+GROUP-X25519:+GROUP-SECP384R1:+GROUP-SECP521R1:%DISABLE_TLS13_COMPAT_MODE"
struct gnu_datum { unsigned char *data; unsigned size; };
static int gnu_set_alpn(void *session, const char *alpn, size_t len)
{
  struct gnu_datum d;
  d.data = (unsigned char *)alpn; d.size = (unsigned)len;
  return A.gnu_alpn(session, &d, 1, 1) == 0;
}
static int gnu_client_session(struct quic_conn *qc, const char *sni,
                              const char *ca_file, const char *alpn,
                              size_t alpn_len)
{
  void *cred = NULL, *session = NULL;
  if (A.gnu_cred_alloc(&cred) != 0) return 0;
  if (ca_file && *ca_file) {
    if (A.gnu_trust_file(cred, ca_file, 1) < 0) goto fail;
  } else if (A.gnu_system_trust(cred) < 0) goto fail;
  if (A.gnu_init(&session, 2) != 0) goto fail;
  if (A.crypto_conf_client(session) != 0) goto fail;
  if (A.gnu_priority(session, GTLS_PRIORITY, NULL) != 0) goto fail;
  A.gnu_set_ptr(session, &qc->ref);
  if (A.gnu_cred_set(session, 1, cred) != 0) goto fail;
  if (!gnu_set_alpn(session, alpn, alpn_len)) goto fail;
  if (sni && *sni) {
    A.gnu_sni(session, 1, sni, strlen(sni));
    qc->sni_z = strdup(sni);
    if (!qc->sni_z) goto fail;
    A.gnu_verify(session, qc->sni_z, 0);
  }
  qc->session = session;
  qc->cred = cred;
  return 1;
fail:
  if (session) A.gnu_deinit(session);
  A.gnu_cred_free(cred);
  free(qc->sni_z); qc->sni_z = NULL;
  return 0;
}
static int gnu_server_session(struct quic_conn *qc, void *cred,
                              const char *alpn, size_t alpn_len)
{
  void *session = NULL;
  if (A.gnu_init(&session, 1) != 0) return 0;
  if (A.crypto_conf_server(session) != 0) goto fail;
  if (A.gnu_priority(session, GTLS_PRIORITY, NULL) != 0) goto fail;
  A.gnu_set_ptr(session, &qc->ref);
  if (A.gnu_cred_set(session, 1, cred) != 0) goto fail;
  if (!gnu_set_alpn(session, alpn, alpn_len)) goto fail;
  qc->session = session;
  return 1;
fail:
  A.gnu_deinit(session);
  return 0;
}
static void h3_destroy(struct h3_session *ss);
static void destroy_conn(struct quic_conn *qc, int send_close)
{
  if (qc->h3) h3_destroy(qc->h3);
  if (qc->conn) {
    if (send_close) {
      ng_path p = conn_path(qc);
      ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
      unsigned char buf[1452];
      ng_close_error e; memset(&e, 0, sizeof(e));
      int64_t nw = A.conn_write_close(qc->conn, &p, 1, &pi, buf, sizeof(buf),
                                      &e, now_ns());
      if (nw > 0) send_packet(qc, buf, (size_t)nw);
    }
    A.conn_del(qc->conn);
  }
  if (qc->session) A.gnu_deinit(qc->session);
  free(qc->sni_z);
  if (qc->cred) A.gnu_cred_free(qc->cred);
  struct raw_stream *s = qc->streams;
  while (s) {
    struct raw_stream *next = s->next;
    buf_free(&s->recv); buf_free(&s->send); free(s);
    s = next;
  }
  if (qc->owns_fd) close(qc->fd);
  reg_clear((void **)conns, conns_len, qc->handle, CONN_BASE);
  free(qc);
}
static void h3_destroy(struct h3_session *ss)
{
  if (ss->qc && ss->qc->h3 == ss) ss->qc->h3 = NULL;
  if (ss->h3) A.h3_del(ss->h3);
  struct h3_stream *st = ss->streams;
  while (st) {
    struct h3_stream *next = st->next;
    struct h3_header *h = st->headers;
    while (h) { struct h3_header *hn = h->next; free(h->name); free(h->value); free(h); h = hn; }
    buf_free(&st->body); buf_free(&st->pending_in);
    free(st->send_body); free(st);
    st = next;
  }
  free(ss->pending);
  for (size_t i = 0; i < sesss_len; i++)
    if (sesss[i] == ss) sesss[i] = NULL;
  free(ss);
}
static void destroy_listener(struct listener *l)
{
  for (size_t i = 0; i < l->conns_len; i++) destroy_conn(l->conns[i], 0);
  free(l->conns); free(l->pending);
  if (l->cred) A.gnu_cred_free(l->cred);
  close(l->fd);
  free(l);
}
static int udp_socket(void)
{
  int fd = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC | SOCK_NONBLOCK, 0);
  return fd;
}
static int resolve_ip4(const char *host, int port, struct sockaddr_in *out)
{
  memset(out, 0, sizeof(*out));
  out->sin_family = AF_INET;
  out->sin_port = htons((uint16_t)port);
  if (inet_pton(AF_INET, host, &out->sin_addr) == 1) return 1;
  if (strcmp(host, "localhost") == 0) {
    inet_pton(AF_INET, "127.0.0.1", &out->sin_addr);
    return 1;
  }
  struct addrinfo hints, *res = NULL;
  memset(&hints, 0, sizeof(hints));
  hints.ai_family = AF_INET;
  hints.ai_socktype = SOCK_DGRAM;
  hints.ai_protocol = IPPROTO_UDP;
  char port_s[8];
  snprintf(port_s, sizeof(port_s), "%d", port);
  if (getaddrinfo(host, port_s, &hints, &res) != 0 || !res) return 0;
  *out = *(struct sockaddr_in *)res->ai_addr;
  freeaddrinfo(res);
  return 1;
}

static int ptr_list_push(struct quic_conn ***arr, size_t *len, size_t *cap,
                         struct quic_conn *qc)
{
  if (*len == *cap) {
    size_t nc = *cap ? *cap * 2 : 8;
    struct quic_conn **na = realloc(*arr, nc * sizeof(void *));
    if (!na) return 0;
    *arr = na; *cap = nc;
  }
  (*arr)[(*len)++] = qc;
  return 1;
}
static struct quic_conn *create_server_conn(struct listener *l,
                                            const ng_pkthd *hd,
                                            const struct sockaddr_storage *src,
                                            socklen_t src_len)
{
  struct quic_conn *qc = calloc(1, sizeof(*qc));
  if (!qc) return NULL;
  qc->fd = l->fd; qc->owns_fd = 0; qc->is_server = 1; qc->listener = l;
  /* Sandbox seccomp blocks unconnected UDP sendto (EPERM) while
     connected send works, so accepted connections get their own
     connected socket bound to the listener port; server_poll also
     drains these sockets (connected demux may steer datagrams). */
  {
    int cfd = udp_socket();
    if (cfd >= 0) {
      int one = 1;
      setsockopt(cfd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
#ifdef SO_REUSEPORT
      setsockopt(cfd, SOL_SOCKET, SO_REUSEPORT, &one, sizeof(one));
#endif
      if (bind(cfd, (struct sockaddr *)&l->local, l->local_len) == 0 &&
          connect(cfd, (struct sockaddr *)src, src_len) == 0) {
        qc->fd = cfd; qc->owns_fd = 1;
      } else close(cfd);
    }
  }
  qc->local = l->local; qc->local_len = l->local_len;
  qc->peer = *src; qc->peer_len = src_len;
  qc->ref.get_conn = crypto_get_conn; qc->ref.user_data = qc;
  if (!gnu_server_session(qc, l->cred, "h3", 2)) { free(qc); return NULL; }
  ng_cid scid; memset(&scid, 0, sizeof(scid)); scid.datalen = 8;
  fill_random(scid.data, 8);
  memcpy(qc->scid, scid.data, 8);
  void *cbs[40]; make_callbacks(cbs, qc);
  unsigned char settings[184], tp[344];
  build_settings(settings, now_ns());
  build_tp(tp, &hd->dcid);
  ng_path p = conn_path(qc);
  void *conn = NULL;
  if (A.conn_server_new(&conn, &hd->scid, &scid, &p, hd->version, 1, cbs, 1,
                        settings, 1, tp, NULL, qc) != 0) {
    A.gnu_deinit(qc->session);
    free(qc);
    return NULL;
  }
  qc->conn = conn;
  A.set_tls_handle(conn, qc->session);
  qc->handle = reg_add((void ***)&conns, &conns_len, &conns_cap, qc, CONN_BASE);
  if (!qc->handle || !ptr_list_push(&l->conns, &l->conns_len, &l->conns_cap, qc) ||
      !ptr_list_push(&l->pending, &l->pending_len, &l->pending_cap, qc)) {
    destroy_conn(qc, 0);
    return NULL;
  }
  return qc;
}
static struct quic_conn *route_conn(struct listener *l, const unsigned char *cid8)
{
  for (size_t i = 0; i < l->conns_len; i++)
    if (memcmp(l->conns[i]->scid, cid8, 8) == 0) return l->conns[i];
  return NULL;
}
static void dispatch_datagram(struct listener *l, const unsigned char *bytes,
                              size_t n, const struct sockaddr_storage *src,
                              socklen_t src_len)
{
  if (n == 0) return;
  struct quic_conn *target = NULL;
  if (bytes[0] & 0x80) {
    ng_pkthd hd; memset(&hd, 0, sizeof(hd));
    if (A.accept_pkt(&hd, bytes, n) != 0) return;
    if (hd.version == 0) return;
    if (hd.dcid.datalen == 8) target = route_conn(l, hd.dcid.data);
    if (!target) {
      if (bytes[0] & 0x30) return;
      target = create_server_conn(l, &hd, src, src_len);
    }
  } else {
    if (n < 9) return;
    target = route_conn(l, bytes + 1);
  }
  if (!target) return;
  for (struct raw_stream *s = target->streams; s; s = s->next)
    if (s->fin_pending) { flush_writes(target); break; }
  target->peer = *src; target->peer_len = src_len;
  ng_path p = conn_path(target);
  ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
  int rc=A.conn_read_pkt(target->conn, &p, 1, &pi, bytes, n, now_ns()); if(qdebug())fprintf(stderr,"server read_pkt n=%zu rc=%d hs=%d\n",n,rc,target->handshake_done);
}

/* ---- OCaml primitives --------------------------------------------------- */
static value pair_i64_int(int64_t a, int b)
{
  CAMLparam0();
  CAMLlocal1(t);
  t = caml_alloc_tuple(2);
  Store_field(t, 0, caml_copy_int64(a));
  Store_field(t, 1, Val_int(b));
  CAMLreturn(t);
}
static value triple_str_int_int(const unsigned char *p, size_t n, int b, int c)
{
  CAMLparam0();
  CAMLlocal2(t, s);
  s = caml_alloc_string(n);
  if (n) memcpy((char *)String_val(s), p, n);
  t = caml_alloc_tuple(3);
  Store_field(t, 0, s);
  Store_field(t, 1, Val_int(b));
  Store_field(t, 2, Val_int(c));
  CAMLreturn(t);
}

CAMLprim value sa_quic_supported_c(value unit)
{
  CAMLparam1(unit);
  CAMLreturn(Val_bool(ensure_api()));
}
CAMLprim value sa_quic_endpoint_create_c(value unit)
{
  CAMLparam1(unit);
  if (!ensure_api()) CAMLreturn(pair_i64_int(0, E_UNSUPPORTED));
  struct endpoint *ep = calloc(1, sizeof(*ep));
  if (!ep) CAMLreturn(pair_i64_int(0, E_NOMEM));
  int64_t h = reg_add((void ***)&eps, &eps_len, &eps_cap, ep, EP_BASE);
  if (!h) { free(ep); CAMLreturn(pair_i64_int(0, E_NOMEM)); }
  CAMLreturn(pair_i64_int(h, 0));
}
CAMLprim value sa_quic_endpoint_destroy_c(value vh)
{
  CAMLparam1(vh);
  int64_t h = Int64_val(vh);
  if (h == 0) CAMLreturn(Val_int(0));
  struct endpoint *ep = ep_of(h);
  if (!ep) CAMLreturn(Val_int(E_INVAL));
  if (ep->listener) destroy_listener(ep->listener);
  reg_clear((void **)eps, eps_len, h, EP_BASE);
  free(ep);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_quic_client_connect_c(value vep, value vhost, value vport,
                                        value vsni, value vca, value valpn)
{
  CAMLparam5(vep, vhost, vport, vsni, vca);
  CAMLxparam1(valpn);
  (void)vep; /* sci ignores the endpoint for client connections */
  if (!ensure_api()) CAMLreturn(pair_i64_int(0, E_UNSUPPORTED));
  const char *host = String_val(vhost);
  int port = Int_val(vport);
  if (!*host || port <= 0 || port > 65535)
    CAMLreturn(pair_i64_int(0, E_INVAL));
  const char *sni = String_val(vsni);
  if (!*sni) sni = host;
  const char *ca = String_val(vca);
  const char *alpn = String_val(valpn);
  size_t alpn_len = caml_string_length(valpn);
  if (alpn_len == 0) { alpn = "h3"; alpn_len = 2; }
  struct sockaddr_in addr;
  if (!resolve_ip4(host, port, &addr)) CAMLreturn(pair_i64_int(0, E_IO));
  int fd = udp_socket();
  if (fd < 0) CAMLreturn(pair_i64_int(0, E_IO));
  if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
    close(fd); CAMLreturn(pair_i64_int(0, E_IO));
  }
  struct quic_conn *qc = calloc(1, sizeof(*qc));
  if (!qc) { close(fd); CAMLreturn(pair_i64_int(0, E_NOMEM)); }
  qc->fd = fd; qc->owns_fd = 1; qc->is_server = 0;
  memcpy(&qc->peer, &addr, sizeof(addr)); qc->peer_len = sizeof(addr);
  qc->local_len = sizeof(qc->local);
  if (getsockname(fd, (struct sockaddr *)&qc->local, &qc->local_len) < 0) {
    close(fd); free(qc); CAMLreturn(pair_i64_int(0, E_IO));
  }
  qc->ref.get_conn = crypto_get_conn; qc->ref.user_data = qc;
  /* copy strings before any allocation that could move OCaml values */
  char *sni_c = strdup(sni), *ca_c = strdup(ca), *alpn_c = dup_range((const unsigned char *)alpn, alpn_len);
  int ok = sni_c && ca_c && alpn_c &&
           gnu_client_session(qc, sni_c, ca_c, alpn_c, alpn_len);
  free(sni_c); free(ca_c); free(alpn_c);
  if (!ok) { close(fd); free(qc); CAMLreturn(pair_i64_int(0, E_IO)); }
  ng_cid dcid, scid;
  memset(&dcid, 0, sizeof(dcid)); dcid.datalen = 8; fill_random(dcid.data, 8);
  memset(&scid, 0, sizeof(scid)); scid.datalen = 8; fill_random(scid.data, 8);
  memcpy(qc->scid, scid.data, 8);
  void *cbs[40]; make_callbacks(cbs, qc);
  unsigned char settings[184], tp[344];
  build_settings(settings, now_ns());
  build_tp(tp, NULL);
  ng_path p = conn_path(qc);
  void *conn = NULL;
  if (A.conn_client_new(&conn, &dcid, &scid, &p, 1, 1, cbs, 1, settings, 1,
                        tp, NULL, qc) != 0) {
    A.gnu_deinit(qc->session);
    if (qc->cred) A.gnu_cred_free(qc->cred);
    free(qc->sni_z);
    close(fd); free(qc);
    CAMLreturn(pair_i64_int(0, E_IO));
  }
  qc->conn = conn;
  A.set_tls_handle(conn, qc->session);
  qc->handle = reg_add((void ***)&conns, &conns_len, &conns_cap, qc, CONN_BASE);
  if (!qc->handle) { destroy_conn(qc, 0); CAMLreturn(pair_i64_int(0, E_NOMEM)); }
  flush_writes(qc);
  CAMLreturn(pair_i64_int(qc->handle, 0));
}
CAMLprim value sa_quic_server_listen_c(value vep, value vport, value vcert,
                                       value vkey)
{
  CAMLparam4(vep, vport, vcert, vkey);
  struct endpoint *ep = ep_of(Int64_val(vep));
  if (!ep || ep->listener) CAMLreturn(Val_int(E_INVAL));
  int port = Int_val(vport);
  if (port <= 0 || port > 65535) CAMLreturn(Val_int(E_INVAL));
  if (!ensure_api()) CAMLreturn(Val_int(E_UNSUPPORTED));
  const char *cert = String_val(vcert), *key = String_val(vkey);
  if (!*cert || !*key) CAMLreturn(Val_int(E_INVAL));
  char *cert_c = strdup(cert), *key_c = strdup(key);
  void *cred = NULL;
  int ok = cert_c && key_c && A.gnu_cred_alloc(&cred) == 0 &&
           A.gnu_key_file(cred, cert_c, key_c, 1) >= 0;
  free(cert_c); free(key_c);
  if (!ok) {
    if (cred) A.gnu_cred_free(cred);
    CAMLreturn(Val_int(E_IO));
  }
  int fd = udp_socket();
  if (fd < 0) { A.gnu_cred_free(cred); CAMLreturn(Val_int(E_IO)); }
  { int one = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
#ifdef SO_REUSEPORT
    setsockopt(fd, SOL_SOCKET, SO_REUSEPORT, &one, sizeof(one));
#endif
  }
  struct sockaddr_in addr;
  memset(&addr, 0, sizeof(addr));
  addr.sin_family = AF_INET;
  addr.sin_port = htons((uint16_t)port);
  addr.sin_addr.s_addr = htonl(INADDR_ANY);
  if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
    close(fd); A.gnu_cred_free(cred); CAMLreturn(Val_int(E_IO));
  }
  struct listener *l = calloc(1, sizeof(*l));
  if (!l) { close(fd); A.gnu_cred_free(cred); CAMLreturn(Val_int(E_NOMEM)); }
  l->fd = fd; l->cred = cred;
  l->local_len = sizeof(l->local);
  if (getsockname(fd, (struct sockaddr *)&l->local, &l->local_len) < 0) {
    close(fd); A.gnu_cred_free(cred); free(l);
    CAMLreturn(Val_int(E_IO));
  }
  ep->listener = l;
  CAMLreturn(Val_int(0));
}

CAMLprim value sa_quic_server_poll_c(value vep, value vtimeout)
{
  CAMLparam2(vep, vtimeout);
  struct endpoint *ep = ep_of(Int64_val(vep));
  if (!ep || !ep->listener) CAMLreturn(Val_int(E_INVAL));
  struct listener *l = ep->listener;
  struct pollfd pfd; pfd.fd = l->fd; pfd.events = POLLIN; pfd.revents = 0;
  int timeout = Int_val(vtimeout);
  if (poll(&pfd, 1, timeout < 0 ? 0 : timeout) < 0 && errno != EINTR)
    CAMLreturn(Val_int(E_IO));
  static unsigned char buf[65536];
  for (int i = 0; i < 256; i++) {
    struct sockaddr_storage src;
    socklen_t src_len = sizeof(src);
    ssize_t rc = recvfrom(l->fd, buf, sizeof(buf), 0,
                          (struct sockaddr *)&src, &src_len);
    if (rc <= 0) break;
    dispatch_datagram(l, buf, (size_t)rc, &src, src_len);
  }
  for (size_t i = 0; i < l->conns_len; i++) {
    struct quic_conn *qc = l->conns[i];
    if (qc->owns_fd) {
      for (int j = 0; j < 256; j++) {
        ssize_t rc = recvfrom(qc->fd, buf, sizeof(buf), 0, NULL, NULL);
        if (rc <= 0) break;
        ng_path p = conn_path(qc);
        ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
        A.conn_read_pkt(qc->conn, &p, 1, &pi, buf, (size_t)rc, now_ns());
      }
    }
  }
  for (size_t i = 0; i < l->conns_len; i++) drive_timers(l->conns[i]);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_quic_server_accept_c(value vep)
{
  CAMLparam1(vep);
  struct endpoint *ep = ep_of(Int64_val(vep));
  if (!ep || !ep->listener) CAMLreturn(pair_i64_int(0, E_INVAL));
  struct listener *l = ep->listener;
  if (l->pending_len == 0) CAMLreturn(pair_i64_int(0, E_AGAIN));
  struct quic_conn *qc = l->pending[0];
  memmove(l->pending, l->pending + 1,
          (l->pending_len - 1) * sizeof(void *));
  l->pending_len--;
  CAMLreturn(pair_i64_int(qc->handle, 0));
}
CAMLprim value sa_quic_conn_poll_c(value vh, value vtimeout)
{
  CAMLparam2(vh, vtimeout);
  struct quic_conn *qc = conn_of(Int64_val(vh));
  if (!qc) CAMLreturn(Val_int(E_INVAL));
  if (!ensure_api()) CAMLreturn(Val_int(E_UNSUPPORTED));
  if (qc->is_server) {
    if (qc->owns_fd) {
      static unsigned char sbuf[65536];
      for (int j = 0; j < 256; j++) {
        ssize_t rc = recvfrom(qc->fd, sbuf, sizeof(sbuf), 0, NULL, NULL);
        if (rc <= 0) break;
        ng_path p = conn_path(qc);
        ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
        A.conn_read_pkt(qc->conn, &p, 1, &pi, sbuf, (size_t)rc, now_ns());
      }
    }
    drive_timers(qc);
    CAMLreturn(Val_int(0));
  }
  flush_writes(qc);
  int wait_ms = Int_val(vtimeout);
  if (wait_ms < 0) wait_ms = 0;
  if (qc->conn) {
    uint64_t now = now_ns(), expiry = A.get_expiry(qc->conn);
    if (expiry > now) {
      int64_t until = (int64_t)((expiry - now) / 1000000);
      if (until < wait_ms) wait_ms = until < 0 ? 0 : (int)until;
    } else wait_ms = 0;
  }
  struct pollfd pfd; pfd.fd = qc->fd; pfd.events = POLLIN; pfd.revents = 0;
  if (poll(&pfd, 1, wait_ms) < 0 && errno != EINTR)
    CAMLreturn(Val_int(E_IO));
  static unsigned char buf[65536];
  for (int i = 0; i < 256; i++) {
    ssize_t rc = recvfrom(qc->fd, buf, sizeof(buf), 0, NULL, NULL);
    if (rc <= 0) break;
    ng_path p = conn_path(qc);
    ng_pktinfo pi; memset(&pi, 0, sizeof(pi));
    int rrc=A.conn_read_pkt(qc->conn, &p, 1, &pi, buf, (size_t)rc, now_ns()); if(qdebug())fprintf(stderr,"client read_pkt n=%zd rc=%d hs=%d\n",rc,rrc,qc->handshake_done);
  }
  drive_timers(qc);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_quic_handshake_c(value vh)
{
  CAMLparam1(vh);
  struct quic_conn *qc = conn_of(Int64_val(vh));
  if (!qc) CAMLreturn(pair_i64_int(0, E_INVAL));
  CAMLreturn(pair_i64_int(qc->handshake_done ? 1 : 0, 0));
}
CAMLprim value sa_quic_conn_close_c(value vh)
{
  CAMLparam1(vh);
  int64_t h = Int64_val(vh);
  if (h == 0) CAMLreturn(Val_int(0));
  struct quic_conn *qc = conn_of(h);
  if (!qc) CAMLreturn(Val_int(E_INVAL));
  if (qc->listener) {
    struct listener *l = qc->listener;
    for (size_t i = 0; i < l->conns_len; i++)
      if (l->conns[i] == qc) {
        memmove(l->conns + i, l->conns + i + 1,
                (l->conns_len - i - 1) * sizeof(void *));
        l->conns_len--;
        break;
      }
    for (size_t i = 0; i < l->pending_len; i++)
      if (l->pending[i] == qc) {
        memmove(l->pending + i, l->pending + i + 1,
                (l->pending_len - i - 1) * sizeof(void *));
        l->pending_len--;
        break;
      }
  }
  destroy_conn(qc, 1);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_quic_stream_open_c(value vh)
{
  CAMLparam1(vh);
  struct quic_conn *qc = conn_of(Int64_val(vh));
  if (!qc) CAMLreturn(pair_i64_int(-1, E_INVAL));
  if (!ensure_api()) CAMLreturn(pair_i64_int(-1, E_UNSUPPORTED));
  int64_t sid = -1;
  if (A.open_bidi(qc->conn, &sid, NULL) != 0)
    CAMLreturn(pair_i64_int(-1, E_IO));
  if (!raw_ensure(qc, sid)) CAMLreturn(pair_i64_int(-1, E_NOMEM));
  CAMLreturn(pair_i64_int(sid, 0));
}
CAMLprim value sa_quic_stream_write_c(value vh, value vsid, value vdata,
                                      value vfin)
{
  CAMLparam4(vh, vsid, vdata, vfin);
  struct quic_conn *qc = conn_of(Int64_val(vh));
  if (!qc) CAMLreturn(pair_i64_int(0, E_INVAL));
  size_t n = caml_string_length(vdata);
  struct raw_stream *s = raw_ensure(qc, Int64_val(vsid));
  if (!s) CAMLreturn(pair_i64_int(0, E_NOMEM));
  if (!buf_append(&s->send, (const unsigned char *)String_val(vdata), n))
    CAMLreturn(pair_i64_int(0, E_NOMEM));
  if (Int_val(vfin) != 0) s->send_fin = 1;
  CAMLreturn(pair_i64_int((int64_t)n, 0));
}
CAMLprim value sa_quic_stream_read_c(value vh, value vsid, value vcap,
                                     value vout)
{
  CAMLparam4(vh, vsid, vcap, vout);
  struct quic_conn *qc = conn_of(Int64_val(vh));
  if (!qc) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_INVAL));
  struct raw_stream *s = raw_get(qc, Int64_val(vsid));
  if (!s) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_AGAIN));
  int64_t cap = Int64_val(vcap);
  if (cap < 0) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_INVAL));
  size_t avail = s->recv.len - s->recv_off;
  size_t n = avail < (size_t)cap ? avail : (size_t)cap;
  if (!Int_val(vout) && n > 0) {
    int fin = (s->recv_fin && s->recv_off + n >= s->recv.len) ? 1 : 0;
    CAMLreturn(triple_str_int_int(NULL, 0, fin, E_INVAL));
  }
  const unsigned char *p = n ? s->recv.p + s->recv_off : NULL;
  /* copy out before mutating offsets (triple allocates) */
  unsigned char *copy = n ? malloc(n) : NULL;
  if (n && !copy) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_NOMEM));
  if (n) memcpy(copy, p, n);
  s->recv_off += n;
  if (s->recv_off >= s->recv.len) { s->recv.len = 0; s->recv_off = 0; }
  int fin = (s->recv_fin && s->recv_off >= s->recv.len) ? 1 : 0;
  int code = (n == 0 && !s->recv_fin) ? E_AGAIN : 0;
  value t = triple_str_int_int(copy, n, fin, code);
  free(copy);
  CAMLreturn(t);
}

struct h3_nv {
  const unsigned char *name, *value;
  size_t namelen, valuelen;
  uint32_t flags, pad;
};
struct h3_reader { void *read_data; };
CAMLprim value sa_http3_session_create_c(value unit)
{
  CAMLparam1(unit);
  if (!ensure_api()) CAMLreturn(pair_i64_int(0, E_UNSUPPORTED));
  struct h3_session *ss = calloc(1, sizeof(*ss));
  if (!ss) CAMLreturn(pair_i64_int(0, E_NOMEM));
  int64_t h = reg_add((void ***)&sesss, &sesss_len, &sesss_cap, ss, SESS_BASE);
  if (!h) { free(ss); CAMLreturn(pair_i64_int(0, E_NOMEM)); }
  CAMLreturn(pair_i64_int(h, 0));
}
CAMLprim value sa_http3_session_bind_c(value vs, value vconn)
{
  CAMLparam2(vs, vconn);
  struct h3_session *ss = sess_of(Int64_val(vs));
  struct quic_conn *qc = conn_of(Int64_val(vconn));
  if (!ss || !qc) CAMLreturn(Val_int(E_INVAL));
  if (!ensure_api()) CAMLreturn(Val_int(E_UNSUPPORTED));
  if (ss->h3 || qc->h3) CAMLreturn(Val_int(E_INVAL));
  ss->qc = qc;
  ss->is_server = qc->is_server;
  void *cbs[14]; make_h3_callbacks(cbs);
  struct { uint64_t max_field; size_t qpack, qpack_enc, blocked;
           int connect_proto; uint32_t pad; } settings;
  memset(&settings, 0, sizeof(settings));
  settings.qpack = 4096; settings.qpack_enc = 4096; settings.blocked = 100;
  void *h3 = NULL;
  int rc = qc->is_server
    ? A.h3_server_new(&h3, 1, cbs, 1, &settings, NULL, ss)
    : A.h3_client_new(&h3, 1, cbs, 1, &settings, NULL, ss);
  if (rc != 0) { ss->qc = NULL; CAMLreturn(Val_int(E_IO)); }
  ss->h3 = h3;
  qc->h3 = ss;
  h3_maybe_bind(ss);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_http3_session_destroy_c(value vs)
{
  CAMLparam1(vs);
  int64_t h = Int64_val(vs);
  if (h == 0) CAMLreturn(Val_int(0));
  struct h3_session *ss = sess_of(h);
  if (!ss) CAMLreturn(Val_int(E_INVAL));
  h3_destroy(ss);
  CAMLreturn(Val_int(0));
}
CAMLprim value sa_http3_submit_request_c(value vs, value vmethod,
                                         value vauth, value vpath,
                                         value vbody)
{
  CAMLparam5(vs, vmethod, vauth, vpath, vbody);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss || ss->is_server) CAMLreturn(pair_i64_int(-1, E_INVAL));
  if (!ensure_api()) CAMLreturn(pair_i64_int(-1, E_UNSUPPORTED));
  if (!ss->qc) CAMLreturn(pair_i64_int(-1, E_INVAL));
  size_t mlen = caml_string_length(vmethod);
  size_t alen = caml_string_length(vauth);
  size_t plen = caml_string_length(vpath);
  size_t blen = caml_string_length(vbody);
  if (mlen == 0 || alen == 0 || plen == 0)
    CAMLreturn(pair_i64_int(-1, E_INVAL));
  char *method = dup_range((const unsigned char *)String_val(vmethod), mlen);
  char *auth = dup_range((const unsigned char *)String_val(vauth), alen);
  char *path = dup_range((const unsigned char *)String_val(vpath), plen);
  unsigned char *body = malloc(blen ? blen : 1);
  if (blen) memcpy(body, String_val(vbody), blen);
  if (!method || !auth || !path || !body) {
    free(method); free(auth); free(path); free(body);
    CAMLreturn(pair_i64_int(-1, E_NOMEM));
  }
  if (!ss->bound) h3_maybe_bind(ss);
  int64_t sid = -1;
  if (A.open_bidi(ss->qc->conn, &sid, NULL) != 0) {
    free(method); free(auth); free(path); free(body);
    CAMLreturn(pair_i64_int(-1, E_IO));
  }
  struct h3_stream *st = h3_ensure(ss, sid);
  if (!st) {
    free(method); free(auth); free(path); free(body);
    CAMLreturn(pair_i64_int(-1, E_NOMEM));
  }
  free(st->send_body);
  st->send_body = body; st->send_len = blen; st->send_off = 0;
  char len_s[24];
  snprintf(len_s, sizeof(len_s), "%zu", blen);
  struct h3_nv nvs[5] = {
    { (const unsigned char *)":method", (const unsigned char *)method, 7, mlen, 0, 0 },
    { (const unsigned char *)":scheme", (const unsigned char *)"https", 7, 5, 0, 0 },
    { (const unsigned char *)":authority", (const unsigned char *)auth, 10, alen, 0, 0 },
    { (const unsigned char *)":path", (const unsigned char *)path, 5, plen, 0, 0 },
    { (const unsigned char *)"content-length", (const unsigned char *)len_s, 14, strlen(len_s), 0, 0 },
  };
  struct h3_reader reader; reader.read_data = (void *)h3_read_data;
  int rc = A.h3_submit_req(ss->h3, sid, nvs, 5, blen ? &reader : NULL, NULL);
  free(method); free(auth); free(path);
  if (rc != 0) CAMLreturn(pair_i64_int(-1, E_IO));
  CAMLreturn(pair_i64_int(sid, 0));
}
CAMLprim value sa_http3_next_request_c(value vs)
{
  CAMLparam1(vs);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss || !ss->is_server) CAMLreturn(pair_i64_int(-1, E_INVAL));
  if (ss->pending_len == 0) CAMLreturn(pair_i64_int(-1, E_AGAIN));
  int64_t sid = ss->pending[0];
  memmove(ss->pending, ss->pending + 1, (ss->pending_len - 1) * sizeof(int64_t));
  ss->pending_len--;
  CAMLreturn(pair_i64_int(sid, 0));
}
CAMLprim value sa_http3_request_field_c(value vs, value vsid, value vname,
                                        value vcap)
{
  CAMLparam4(vs, vsid, vname, vcap);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_INVAL));
  struct h3_stream *st = h3_get(ss, Int64_val(vsid));
  if (!st) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_AGAIN));
  const char *name = String_val(vname);
  size_t nlen = caml_string_length(vname);
  const char *found = NULL;
  for (struct h3_header *h = st->headers; h; h = h->next)
    if (strlen(h->name) == nlen && memcmp(h->name, name, nlen) == 0) {
      found = h->value; break;
    }
  if (!found) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_AGAIN));
  size_t vlen = strlen(found);
  int64_t cap = Int64_val(vcap);
  if (cap < 0) CAMLreturn(triple_str_int_int(NULL, (size_t)vlen, (int)vlen, E_INVAL));
  if (cap == 0) CAMLreturn(triple_str_int_int(NULL, 0, (int)vlen, 0));
  size_t n = vlen < (size_t)cap ? vlen : (size_t)cap;
  int code = n != vlen ? E_TRUNC : 0;
  /* second component carries full length for out_len */
  CAMLreturn(triple_str_int_int((const unsigned char *)found, n, (int)vlen, code));
}
CAMLprim value sa_http3_submit_response_c(value vs, value vsid, value vstatus,
                                          value vbody)
{
  CAMLparam4(vs, vsid, vstatus, vbody);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss || !ss->is_server) CAMLreturn(Val_int(E_INVAL));
  if (!ensure_api()) CAMLreturn(Val_int(E_UNSUPPORTED));
  size_t blen = caml_string_length(vbody);
  struct h3_stream *st = h3_ensure(ss, Int64_val(vsid));
  if (!st) CAMLreturn(Val_int(E_NOMEM));
  unsigned char *body = malloc(blen ? blen : 1);
  if (!body) CAMLreturn(Val_int(E_NOMEM));
  if (blen) memcpy(body, String_val(vbody), blen);
  free(st->send_body);
  st->send_body = body; st->send_len = blen; st->send_off = 0;
  char status_s[16], len_s[24];
  snprintf(status_s, sizeof(status_s), "%d", Int_val(vstatus));
  snprintf(len_s, sizeof(len_s), "%zu", blen);
  struct h3_nv nvs[2] = {
    { (const unsigned char *)":status", (const unsigned char *)status_s, 7, strlen(status_s), 0, 0 },
    { (const unsigned char *)"content-length", (const unsigned char *)len_s, 14, strlen(len_s), 0, 0 },
  };
  struct h3_reader reader; reader.read_data = (void *)h3_read_data;
  int rc = A.h3_submit_resp(ss->h3, Int64_val(vsid), nvs, 2, &reader);
  CAMLreturn(Val_int(rc != 0 ? E_IO : 0));
}
CAMLprim value sa_http3_response_status_c(value vs, value vsid)
{
  CAMLparam2(vs, vsid);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss) CAMLreturn(pair_i64_int(0, E_INVAL));
  struct h3_stream *st = h3_get(ss, Int64_val(vsid));
  if (!st || st->status == 0) CAMLreturn(pair_i64_int(0, E_AGAIN));
  CAMLreturn(pair_i64_int(st->status, 0));
}
CAMLprim value sa_http3_stream_read_c(value vs, value vsid, value vcap,
                                      value vout)
{
  CAMLparam4(vs, vsid, vcap, vout);
  struct h3_session *ss = sess_of(Int64_val(vs));
  if (!ss) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_INVAL));
  struct h3_stream *st = h3_get(ss, Int64_val(vsid));
  if (!st) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_AGAIN));
  int64_t cap = Int64_val(vcap);
  if (cap < 0) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_INVAL));
  size_t avail = st->body.len - st->body_off;
  size_t n = avail < (size_t)cap ? avail : (size_t)cap;
  if (!Int_val(vout) && n > 0) {
    int fin = (st->body_fin && st->body_off + n >= st->body.len) ? 1 : 0;
    CAMLreturn(triple_str_int_int(NULL, 0, fin, E_INVAL));
  }
  unsigned char *copy = n ? malloc(n) : NULL;
  if (n && !copy) CAMLreturn(triple_str_int_int(NULL, 0, 0, E_NOMEM));
  if (n) memcpy(copy, st->body.p + st->body_off, n);
  st->body_off += n;
  int fin = (st->body_fin && st->body_off >= st->body.len) ? 1 : 0;
  int code = (n == 0 && !st->body_fin) ? E_AGAIN : 0;
  value t = triple_str_int_int(copy, n, fin, code);
  free(copy);
  CAMLreturn(t);
}
CAMLprim value sa_quic_client_connect_bc(value *argv, int argn)
{
  (void)argn;
  return sa_quic_client_connect_c(argv[0], argv[1], argv[2], argv[3],
                                  argv[4], argv[5]);
}
