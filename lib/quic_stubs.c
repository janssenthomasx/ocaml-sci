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
             "libraries present; protocol machine pending");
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
