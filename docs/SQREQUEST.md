# sqrequest backend interface (bear -> lion)

SA program replacing Bun fetch: direct TLS with the Bun-shaped
ClientHello, HTTP/1.1 on top.  Branch `bear-ocaml-asm`.

## Recommended path

Call `sa_std_tls_shaped_connect(host, host_len, port, profile,
profile_len, out_handle)` with profile exactly `{"preset":"bun"}`
(optionally `ca_file`, `sni`, `verify_host`,
`insecure_skip_verify`, `cert_file`+`key_file`), then
`sa_std_tls_shaped_write` (loop until all bytes written; returns
actual count) and `sa_std_tls_shaped_read` (cap-bounded), then
`sa_std_tls_shaped_close`.  Write the HTTP/1.1 request yourself;
handle Content-Length / chunked yourself.  ALPN is http/1.1 only,
no h2.

Fidelity rules: pass only the preset (explicit alpn/groups/sigalgs
overrides change the fingerprint; ciphersuites override drops the
17-cipher advertisement).  Use a domain host: IP hosts send no SNI
and JA3 changes.  With SNI: JA3
`1523504b38f0fae0d881d4b6554aac1b`, JA4
`t13d1713h1_5b57614c22b0_7f527383e249`.  17 ciphers advertised in
BoringSSL order, extension order SNI,23,65281,10,11,35,16,5,13,18,
51,45,43, supported_versions offers 0304+0303 (server selecting
1.2 fails honestly; native client is 1.3-only), key_share is
X25519MLKEM768 hybrid (1216B) plus X25519.

## ML-KEM

SA externs (interp + ASM, deterministic internal form, caller
supplies seed randomness; in/out must not overlap; 0=ok, 1=null
or FIPS 203 section 7 check failure):

    sa_mlkem768_keygen(&d, &z, &out_ek, &out_dk) -> i32
    sa_mlkem768_encaps(&ek, &m, &out_ss, &out_ct) -> i32
    sa_mlkem768_decaps(&dk, &ct, &out_ss) -> i32

d/z/m 32B, ek 1184, dk 2400, ct 1088, ss 32.  Bad ct decaps
still returns 0 with implicit-rejection ss.  No constant-time
claims: correctness-first, decaps selection branches.  Do not
advertise CT.

## Socket and memory boundaries

- `sa_net_tcp_connect` returns an opaque handle, not an fd.
  `sa_fd_read/write/close` are raw-fd single syscalls returning
  byte counts, -1 plus `sa_last_errno`.
- `sa_std_tls_shaped_start_tls` / `sa_std_tls_client_start_tls`
  take a raw fd only (sci `Fd(i32)`), ownership transfers on both
  success and failure, interp and ASM identical.  Pre-connect /
  proxy-tunnel path: `sa_std_net_tcp_connect_timeout` ->
  `sa_std_fd_into_raw(stream, &fd)` -> `start_tls(fd, ...)`.
  Do not pass the stream handle directly.
- ASM heap is a static 256MiB arena shared by size-class and raw
  bump allocation; exhaustion prints a diagnostic and exits 235
  (40 for realloc).  Each TLS connection raw-allocates roughly
  600KiB (transcript/flight/record buffers); budget concurrency.
- `arena_alloc` is never recycled per block.  Long-lived sqrequest
  must use plain `alloc` and release with `!p`; only alloc-root
  releases actually recycle.
- Interp limits differ (1GiB single-block cap, no 256MiB total);
  budget by ASM numbers.
- fn-size guard: over 2000 flattened instructions warns, over
  5000 errors, cannot be disabled.  Split HTTP build/parse/JSON
  into small functions.
- TLS handshake/read/write timeout defaults to 15s on both
  routes (interp and ASM setsockopt).  Profile extension key
  `timeout_ms` (integer milliseconds, 0 or absent = 15000,
  valid 0..600000; negative, over-range, string or fractional
  values fail -22 before dialing) overrides it for shaped
  connect/start_tls.  TCP connect timeout is still yours via
  `connect_timeout` pre-connect.
- No session resumption, no GREASE (`grease:true` -> -1), HRR
  only via P-256 share + cookie.

## Content-Encoding dlcodec (br / zstd)

Callback-free streaming decoder handles (relay 68783); the pump
loop, `read_fn`/`write_fn` and their exception semantics stay in
the frontend.  Interp and `--link=dynamic` ASM dlopen
`libbrotlidec.so.1` / `libzstd.so.1` lazily (no DT_NEEDED);
static ASM cannot dlopen and reports LIB_MISSING.  Test-fixture
overrides: `SA_DLCODEC_BROTLI_LIB`, `SA_DLCODEC_ZSTD_LIB`.

    sa_dlcodec_open(&kind, kind_len, &out_handle) -> u32
    sa_dlcodec_feed(handle, &in, in_len, &out, out_cap,
                    &in_used, &out_len) -> u32
    sa_dlcodec_finish(handle) -> u32
    sa_dlcodec_error(handle, &out, cap, &out_len) -> u32
    sa_dlcodec_close(handle) -> u32

`kind` is exactly `br` or `zstd`.  Status: 0 OK/NEED_INPUT,
1 MORE_OUTPUT, 2 FRAME_END, 3 LIB_MISSING, 4 DECODE_ERROR,
5 TRUNCATED, 6 INVALID, 7 SYMBOL_MISSING, 8 CREATE_FAILED,
9 NOMEM, 10 BUFFER_TOO_SMALL (error text only, `out_len` = needed).

Pump: feed each read chunk until `in_used` covers it and status is
not MORE_OUTPUT (re-feed the unconsumed remainder; MORE_OUTPUT
with everything consumed means re-feed 0 bytes to drain).  Push
`out_len` bytes after every feed, including on DECODE_ERROR --
bytes produced before the error are valid and not recalled.
FRAME_END may leave `in_used < in_len` (concatenated frame follows:
keep feeding the remainder; a 0-byte feed at a boundary returns
FRAME_END again).  At input EOF call `finish`: FRAME_END means a
complete stream, TRUNCATED means the frame never finished.
`error` returns the last decode error text (zstd
`ZSTD_getErrorName`, or `brotli decode error`).  Always `close`
(including after errors); double close is INVALID, not a crash.

Fallback rule: only LIB_MISSING from `open` may fall back to a
system decoder subprocess.  SYMBOL_MISSING / CREATE_FAILED /
DECODE_ERROR / TRUNCATED are hard failures -- never fall back,
never pass compressed bytes through.  Handles are multi-instance
and independent (loader cache is lock-protected, decode holds no
global lock); drive one handle from one owner at a time.
`out_cap` 1..16MiB, `in_len` 0..64MiB per feed.
