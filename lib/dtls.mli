(** DTLS 1.2 pure core (RFC 6347) for the [sa_std_dtls_*] family.

    Record/handshake framing, fragment reassembly, TLS 1.2 PRF key
    schedule, HelloVerifyRequest cookie, and AEAD nonce/additional-data
    construction. Transport and session state live with the caller;
    this module is deterministic and socket-free so it can be unit
    tested against RFC vectors. *)

val version : int
(** 0xfefd, DTLS 1.2 record version. *)

type record = {
  content_type : int;
  epoch : int;
  seq : int64;  (** 48-bit sequence number *)
  fragment : string;
}

val encode_record : record -> string
val decode_record : string -> (record * int) option
(** [None] on truncation or a non-DTLS version; [int] is bytes used. *)

type handshake = {
  msg_type : int;
  total_len : int;
  msg_seq : int;
  frag_offset : int;
  body : string;
}

val encode_handshake : handshake -> string
val decode_handshake : string -> handshake option

(** Fragment reassembly for one handshake message. *)
type reassembler

val reassembler_create : total_len:int -> reassembler
val reassembler_add : reassembler -> offset:int -> string -> bool
(** [true] once every byte has arrived; out-of-range fragments are
    rejected ([false], no state change beyond prior fragments). *)

val reassembler_body : reassembler -> string option

type prf_hash = Sha256 | Sha384
(** TLS 1.2 PRF hash: SHA256 for AES-128-GCM suites, SHA384 for
    AES-256-GCM suites (RFC 5288). *)

val hmac_sha256 : key:string -> string -> string
val hmac : prf_hash -> key:string -> string -> string
val prf :
  prf_hash -> secret:string -> label:string -> seed:string -> int -> string

val master_secret :
  prf_hash ->
  pre_master:string ->
  client_random:string ->
  server_random:string ->
  string

type key_block = {
  client_write_key : string;
  server_write_key : string;
  client_write_iv : string;  (** 4-byte AEAD salt *)
  server_write_iv : string;
}

val key_block :
  prf_hash ->
  master:string ->
  client_random:string ->
  server_random:string ->
  key_len:int ->
  key_block

val cookie_make : secret:string -> client_addr:string -> params:string -> string
val cookie_verify :
  secret:string -> client_addr:string -> params:string -> string -> bool
(** 32-byte HMAC cookie; verify is constant-time. *)

val aead_nonce : salt:string -> epoch:int -> seq:int64 -> string
(** 12-byte nonce: salt(4) || epoch(2) || seq(6). *)

val aead_additional_data : record -> plaintext_len:int -> string
(** epoch||seq || type || version || plaintext length (RFC 6347 4.1.2.1
    with the AEAD construction of RFC 5288). *)

(** {1 DTLS 1.2 server session}

    Native session layer for [sa_std_dtls_server_*] (sci semantics in
    [src/runtime/sa_dtls.zig], OpenSSL-backed there): ECDHE P-256 +
    AES-128/256-GCM, HelloVerifyRequest cookie, Finished
    verification, app-data read/write. The UDP fd stays caller-owned
    (sci BIO_NOCLOSE). Status codes: 0 ok, -5 io/handshake failure,
    -22 invalid argument (caller-side handle checks). *)

type session

val accept_fd :
  Tls_server.ctx ->
  Unix.file_descr ->
  rng:(int -> string) ->
  (session, int) result
(** Full DTLS 1.2 handshake over a bound UDP fd; learns the peer
    from the first datagram. [Error -5] on handshake/transport
    failure, cert/key mismatch, or no common ECDHE+AES-GCM suite.
    Certificate keys: RSA, RSA-PSS, ECDSA P-256/P-384, Ed25519. *)

val read : session -> cap:int -> (string, int) result
(** Up to [cap] bytes of app data (one record, leftovers buffered).
    [Error -5] on close_notify/alert, transport failure, dead
    session, or [cap <= 0] (sci [SSL_read] <= 0). *)

val write : session -> string -> (int, int) result
(** Send all bytes (record-chunked), return count. [Error -5] on
    failure, dead session, or empty input. *)

val close : session -> int
(** Best-effort encrypted close_notify, mark dead, return 0.
    Does not close the fd. *)
