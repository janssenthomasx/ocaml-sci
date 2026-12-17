(** Native TLS 1.3 server core for the [sa_std_tls_server_*] family
    (18 externs in sci [sa_std/net/tls_server.sai], semantics in sci
    [src/runtime/sa_tls_server.zig], which dlopens OpenSSL).

    Self-contained replacement for that backend: PEM/DER parsing,
    certificate/private-key loading and matching, ClientHello
    parsing, ServerHello / EncryptedExtensions / Certificate /
    CertificateVerify / Finished construction, TLS 1.3 key schedule
    (HKDF SHA-256/SHA-384), X25519, AES-128/256-GCM record
    protection, RSA-PSS / ECDSA P-256/P-384 / Ed25519 signing, ALPN
    selection, version-bound validation, mutual-TLS client
    certificate verification, and the negotiated / peer-chain /
    status JSON documents.

    Handle tables, pointer and out-slot stores stay with the caller;
    see [docs/TLS_SERVER_BATCH.md] for per-extern merge points,
    error-code/out-zeroing order, and deviations from OpenSSL
    (TLS 1.3 only: no TLS 1.2, no HelloRetryRequest, no session
    tickets, X25519 only).

    Fallible entry points return sci status codes in [Error]:
    0 ok, -1 unsupported, -5 io, -12 no memory (never returned),
    -22 invalid argument, -100 TLS verify. *)

val status_ok : int
(** 0, SA_TLS_SERVER_OK. *)

val status_unsupported : int
(** -1, SA_TLS_SERVER_ERR_UNSUPPORTED. *)

val status_io : int
(** -5, SA_STD_ERR_IO (handshake / transport failure). *)

val status_no_memory : int
(** -12, SA_TLS_SERVER_ERR_NO_MEMORY; never returned here. *)

val status_invalid : int
(** -22, SA_TLS_SERVER_ERR_INVALID_ARGUMENT. *)

val status_tls_verify : int
(** -100, SA_TLS_SERVER_ERR_TLS_VERIFY. *)

val supported : unit -> bool
(** Always [true]. Merge point for [sa_std_tls_server_supported]
    (write u32 1, return 0). *)

val status_json : unit -> string
(** [{"module":"tls_server","backend":"native-ocaml","supported":true,"protocolMachine":true}]
    Same shape as sci; backend value differs from sci's ["openssl"]
    (see batch doc). *)

val random_bytes : int -> string
(** [n] bytes from [/dev/urandom]; raises [Failure] if unavailable.
    Handshake entry points take an [rng] for deterministic tests. *)

(** {1 JSON helpers} *)

val json_escape : string -> string
(** Escape for a JSON string literal. sci inserts ALPN raw; output
    is identical for protocol names without quote/backslash/control
    bytes. *)

val negotiated_json_of :
  version:string -> cipher:string -> alpn:string -> string
(** [{"version":...,"cipher":...,"alpn":...}] as sci
    [sa_std_tls_server_negotiated_json] (empty [alpn] when none,
    cipher ["NONE"] before a cipher exists). *)

val peer_cert_chain_json_of_ders : string list -> string
(** Decoded peer chain, leaf first, sci field order: [subject]/
    [issuer] OpenSSL spaced display form ([CN = localhost]),
    [sha256_fingerprint] colon uppercase hex, [common_name],
    [san_dns], [san_ip] (IPv4 dotted, other lengths colon uppercase
    hex bytes as sci), [not_before]/[not_after] epoch seconds,
    [serial_hex] raw serial uppercase. Unparseable fields give
    ["fields_parsed":false] after the fingerprint, as sci. Empty
    list: [{"certificates":[]}]. *)

(** {1 Buffer registry}

    sci registered-string convention: 1-based handles, freed slots
    reused lowest-first. *)

type buffer_registry

val buffer_registry_create : unit -> buffer_registry
val buffer_register : buffer_registry -> string -> int
val buffer_data : buffer_registry -> int -> string option
(** [None] for 0 / out of range / freed (sci: null pointer). *)

val buffer_len : buffer_registry -> int -> int
(** Length, or 0 for an invalid handle. *)

val buffer_free : buffer_registry -> int -> int
(** 0 for handle 0 or live; -22 out of range / double free. *)

(** {1 PEM and ALPN parsing (pure)} *)

val pem_blocks : label:string -> string -> (string list, int) result
(** Every [BEGIN <label>] block decoded, in order (sci
    [pemBlocksToDer]); text outside blocks ignored. [Error -22] on
    missing END marker or bad base64. *)

val parse_alpn_csv : string -> (string list, int) result
(** Comma-separated, pieces trimmed of space/tab, server preference
    = list order. Empty string [Ok []] (clears). Empty piece or
    piece over 255 bytes: [Error -22], keep the previous list. *)

val select_alpn : server:string list -> client:string list -> string option
(** First server protocol the client offered; [None] = NOACK,
    handshake continues without ALPN (sci select callback). *)

(** {1 Server context} *)

type ctx
(** Certificate chain + private key + [ctx_set_*] options. Caller
    owns the handle table; handle 0 / unknown maps to -22 there. *)

val create_memory :
  cert_pem:string -> key_pem:string -> (ctx, int) result
(** [sa_std_tls_server_ctx_create_memory]: first CERTIFICATE block
    is the leaf, further blocks the chain; key is first block of
    first label present in sci order PRIVATE KEY / RSA PRIVATE KEY /
    EC PRIVATE KEY (RSA, RSA-PSS, EC P-256/P-384, Ed25519). Empty
    input, no cert/key block, missing END, bad base64: [Error -22].
    Bad DER, unsupported key type/curve, key not matching leaf
    ([SSL_CTX_check_private_key]): [Error -5]. *)

val create_files :
  cert_path:string -> key_path:string -> (ctx, int) result
(** [sa_std_tls_server_ctx_create] minus the host-authority policy
    gate (caller gates both paths before reading, as sci). Path
    >= 4096 bytes: [Error -22]; unreadable/unparseable: [Error -5].
    Only the first certificate is used (sci
    [SSL_CTX_use_certificate_file]) and key match is not checked
    here (deferred to [accept], failing -5 there). *)

val ctx_set_alpn : ctx -> string -> (unit, int) result
(** Replace ALPN list; empty clears; [Error -22] keeps previous. *)

val ctx_require_client_cert :
  ctx -> ca_pem:string option -> (unit, int) result
(** [Some pem] = trust-anchor file contents (caller reads
    [ca_path]); no CERTIFICATE block / bad base64: [Error -5] as
    sci's failed [SSL_CTX_load_verify_locations]. [None] (empty
    [ca_path]) loads the OS default bundle; [Error -5] if none
    readable. Afterwards [accept] fails -100 without a verified
    client certificate. *)

val ctx_set_version_bounds :
  ctx -> min_version:int -> max_version:int -> (unit, int) result
(** 0 unbounded, 2 TLS 1.2, 3 TLS 1.3, else [Error -22]. sci order:
    min applied before max is validated, so invalid max returns
    -22 with new min already applied. Bounds excluding TLS 1.3 are
    stored; [accept] then fails -1 (no TLS 1.2 stack). *)

val ctx_alpn : ctx -> string list
val ctx_version_bounds : ctx -> int * int
val ctx_requires_client_cert : ctx -> bool

(** {1 ClientHello parsing and negotiation (pure)} *)

type client_hello = {
  legacy_version : int;
  random : string;
  session_id : string;
  ciphers : int list;
  supported_versions : int list;
  key_shares : (int * string) list;
  supported_groups : int list;
  sigalgs : int list;
  alpn : string list;
  has_sni : bool;
  raw : string;
}

val parse_client_hello : string -> (client_hello, int) result
(** One ClientHello handshake message (type byte 1 first).
    [Error -5] on structural problems or trailing bytes. *)

val cipher_name : int -> string
(** [0x1301] TLS_AES_128_GCM_SHA256, [0x1302]
    TLS_AES_256_GCM_SHA384, [0x1303] TLS_CHACHA20_POLY1305_SHA256,
    else [NONE]. *)

val negotiate_cipher : int list -> int option
(** Server preference 0x1301, then 0x1302, then 0x1303
    (ChaCha20-Poly1305, SHA-256 key schedule, 32-byte key). *)

val negotiate_sigalg : ctx -> int list -> int option
(** CertificateVerify algorithm for the ctx key among the client's
    [signature_algorithms]: RSA rsa_pss_rsae_sha256/384/512
    (0x0804/5/6 in that preference), RSA-PSS key rsa_pss_pss_*
    (0x0809/a/b), P-256 0x0403, P-384 0x0503, Ed25519 0x0807. *)

(** {1 Handshake message construction (pure)} *)

val build_server_hello :
  random:string ->
  session_id:string ->
  cipher:int ->
  key_share:string ->
  string
(** Legacy 0x0303, echoed session id, supported_versions TLS 1.3,
    X25519 key_share. *)

val build_encrypted_extensions :
  alpn:string option -> ack_sni:bool -> string

val build_certificate_request : unit -> string
(** Empty context; signature_algorithms verified for client certs
    (RSA-PSS, ECDSA P-256/P-384, Ed25519). *)

val build_certificate : string list -> string
(** DER chain leaf first, empty context/extensions. *)

val certificate_verify_content :
  client:bool -> transcript_hash:string -> string
(** 64 spaces + ["TLS 1.3, server|client CertificateVerify"] + NUL
    + transcript hash. *)

val build_certificate_verify :
  ctx ->
  sigalg:int ->
  transcript_hash:string ->
  rng:(int -> string) ->
  (string, int) result
(** Sign server CertificateVerify content with the ctx key (PSS
    salt / ECDSA nonce from [rng]). [Error -5] if sigalg does not
    fit the key or key does not match the certificate. *)

val build_client_certificate_verify :
  ctx ->
  sigalg:int ->
  transcript_hash:string ->
  rng:(int -> string) ->
  (string, int) result
(** As [build_certificate_verify] but client CertificateVerify
    content, for shaped client-certificate response. *)

val build_client_certificate : context:string -> string list -> string
(** Certificate message echoing the CertificateRequest [context];
    empty chain is the empty-Certificate response. *)

val finished_verify_data :
  cipher:int -> traffic_secret:string -> transcript_hash:string -> string

val build_finished : string -> string

(** {1 Key schedule (pure)} *)

val hkdf_expand_label :
  cipher:int ->
  secret:string ->
  label:string ->
  context:string ->
  len:int ->
  string

type handshake_keys = {
  handshake_secret : string;
  client_hs_secret : string;
  server_hs_secret : string;
  client_hs_key : string;
  client_hs_iv : string;
  server_hs_key : string;
  server_hs_iv : string;
}

val derive_handshake_keys :
  cipher:int -> shared:string -> transcript_hash:string -> handshake_keys
(** From X25519 shared secret and Transcript-Hash(CH..SH). *)

type application_keys = {
  client_app_secret : string;
  server_app_secret : string;
  client_app_key : string;
  client_app_iv : string;
  server_app_key : string;
  server_app_iv : string;
}

val derive_application_keys :
  cipher:int ->
  handshake_secret:string ->
  transcript_hash:string ->
  application_keys
(** From handshake secret and Transcript-Hash(CH..server Finished). *)

(** {1 Sessions} *)

type transport = {
  recv_exact : int -> string;  (** exactly [n] bytes or [End_of_file] *)
  send_all : string -> unit;  (** all bytes or raise *)
}

type session

val accept_transport :
  ctx -> transport -> rng:(int -> string) -> (session, int) result
(** Full TLS 1.3 handshake incl. client Finished and, when
    required, client-certificate verification. [Error -1] bounds
    exclude TLS 1.3; [Error -100] required client cert absent or
    unverified; [Error -5] other handshake/transport failure.
    Fatal alert sent best-effort before failing. *)

val accept_fd :
  ctx -> Unix.file_descr -> rng:(int -> string) -> (session, int) result
(** Over a connected fd; fd not closed on failure or [close]
    (sci [SSL_set_fd] ownership). *)

val read : session -> cap:int -> (string, int) result
(** Up to [cap] bytes, possibly fewer (one record, leftovers
    buffered). [Error -5] on close_notify, alert, transport
    failure, dead session, or [cap <= 0] (sci [SSL_read] = 0).
    KeyUpdate handled transparently. *)

val write : session -> string -> (int, int) result
(** Send all bytes (record-chunked), return count. [Error -5] on
    failure, dead session, or empty input (sci [SSL_write] = 0). *)

val close : session -> int
(** Best-effort encrypted close_notify, mark dead, return 0.
    Does not close the fd. *)

val negotiated_json : session -> string
val peer_cert_chain_json : session -> string

val session_verify_result : session -> int
(** 0 when no client cert required or chain verified; else
    X509_V_ERR_* (9 not yet valid, 10 expired, 20 issuer not found,
    21 leaf signature). Required-but-bad is reported by [accept]
    as -100, so a live session normally reports 0. *)

(** {1 Primitives (vectors / reuse)} *)

val sha256 : string -> string
val sha384 : string -> string
val sha512 : string -> string

val x25519 : scalar:string -> u:string -> string
(** RFC 7748; all-zero result = small-order peer key, reject. *)

val aes_gcm_encrypt :
  key:string -> nonce:string -> aad:string -> string -> string * string
(** AES-128/256-GCM, 12-byte nonce: [(ciphertext, tag)]. *)

val aes_gcm_decrypt :
  key:string ->
  nonce:string ->
  aad:string ->
  ciphertext:string ->
  tag:string ->
  string option

(** {1 DTLS 1.2 server reuse}

    Primitives for the [sa_std_dtls_*] session layer in [Dtls]:
    certificate chain access, TLS 1.2 ServerKeyExchange signing,
    and ephemeral P-256 ECDHE. *)

val ctx_chain_ders : ctx -> string list
val ctx_key_matches : ctx -> bool
val ctx_key_kind :
  ctx -> [ `Rsa | `Rsa_pss | `Ec256 | `Ec384 | `Ed25519 ]

val ctx_sign_tls12 :
  ctx -> sigalg:int -> string -> rng:(int -> string) -> string option
(** 0x0401/0x0501/0x0601 RSA PKCS#1 v1.5 SHA-256/384/512,
    0x0809/0x080a/0x080b RSA-PSS SHA-256/384/512 (PSS key only),
    0x0403 ECDSA P-256 SHA-256, 0x0503 ECDSA P-384 SHA-384,
    0x0807 Ed25519; [None] when the algorithm does not fit the
    ctx key. *)

val ecdhe_p256_keypair :
  rng:(int -> string) -> (string * string) option
(** [(private scalar, uncompressed public point)]. *)

val ecdhe_p256_shared : priv:string -> string -> string option
(** X coordinate of the shared point; [None] on an invalid peer
    point or scalar. *)

val ecdsa_verify_spki :
  spki:string -> hash_code:int -> string -> string -> bool
(** Verify an ECDSA signature (DER) against a raw
    SubjectPublicKeyInfo DER, P-256 or P-384.  [hash_code]:
    0=SHA-256, 1=SHA-384, 2=SHA-512. *)

val ed_public_key : string -> string
val ed_sign : string -> string -> string
val ed_verify : string -> string -> string -> bool

val aes_ctr_crypt : key:string -> iv:string -> string -> string
(** AES-CTR with 128-bit big-endian counter (OpenSSH aes256-ctr). *)
