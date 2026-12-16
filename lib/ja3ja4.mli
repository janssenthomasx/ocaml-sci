(** Pure ClientHello fingerprint functions for the tls_shaped family:
    [sa_std_tls_shaped_hello_ja3], [sa_std_tls_shaped_hello_ja3_string]
    and [sa_std_tls_shaped_hello_ja4].  Semantics mirror sci
    [src/runtime/sa_tls_shaped_ja3.zig] exactly (parseHello /
    buildJa3String / buildJa4 / isGrease / writeOut), declared in
    [sa_std/net/tls_client.sai].  The input is the captured ClientHello
    handshake message bytes (starting at the handshake type byte 1),
    never an estimate.  Handle lookup, hello capture and pointer /
    out_len stores stay with the caller; see
    [docs/TLS_SHAPED_BATCH.md] for merge points and the remaining
    shaped externs. *)

val status_ok : int
(** 0, SA_STD_OK. *)

val status_invalid : int
(** -22, SA_STD_ERR_INVALID_ARGUMENT: unknown handle, no captured
    hello, unparseable hello, or null out_len in sci. *)

val status_no_memory : int
(** -12, SA_STD_ERR_NO_MEMORY.  This module never returns it. *)

val status_truncated : int
(** 9, SA_STD_ERR_TRUNCATED: output cap smaller than the result.
    sci still copies the cap-sized prefix and sets out_len to the
    full length. *)

(** Parsed ClientHello fields, in wire order, GREASE already filtered
    exactly where sci filters it: ciphers, extension types, supported
    groups and supported versions are GREASE-filtered; signature
    algorithms and point formats are not.  Lists are capped at sci's
    fixed array sizes (ciphers/extensions 128, curves/sigalgs 64,
    point formats 32, supported versions 16); overflow entries are
    silently dropped, as in sci. *)
type hello_info = {
  legacy_version : int;
  ciphers : int list;
  extensions : int list;
  curves : int list;
  point_formats : int list;
  supported_versions : int list;
  sigalgs : int list;
  has_sni : bool;
  alpn_first_char : char;
  alpn_last_char : char;
}

val is_grease : int -> bool
(** sci isGrease: both bytes equal and low nibble 0xa. *)

val parse_hello : string -> hello_info option
(** sci parseHello.  [None] when the message type is not 1 or a
    required field runs past the end.  Extensions are optional;
    a truncated trailing extension stops extension parsing but
    keeps what was already collected; malformed extension bodies
    are skipped, not fatal. *)

val ja3_string_of_info : hello_info -> string
(** sci buildJa3String: decimal ids dash-joined in wire order. *)

val ja3_of_info : hello_info -> string
(** 32-char lowercase MD5 hex of [ja3_string_of_info]. *)

val ja4_of_info : hello_info -> string
(** sci buildJa4, 36 chars.  Version is the max of
    supported_versions and legacy_version.  Cipher part is sha256
    first-12 over sorted cipher 4-hex ids; extension part excludes
    SNI/ALPN and appends sigalgs in wire order after [_].  Empty
    parts are twelve zeros.  Counts capped at 99. *)

val ja3_string_of_hello : string -> string option
val ja3_of_hello : string -> string option
val ja4_of_hello : string -> string option
(** parse + build; [None] exactly when [parse_hello] is [None]. *)

val md5_hex : string -> string
val sha256_hex : string -> string
val ja4_hash12 : string -> string
(** Hash primitives; [ja4_hash12] is sha256 hex first 12 chars. *)

val write_out : cap:int -> bytes:string -> int * string
(** Pure core of sci writeOut for a non-null out_len: [(status,
    prefix_to_copy)].  cap=0 -> (0,""); 0<cap<len -> (9, prefix);
    cap>=len -> (0, bytes); cap<0 -> (-22, "").  Caller sets
    out_len to the full length in every non-invalid case. *)
