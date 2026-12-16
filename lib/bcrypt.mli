(** Native bcrypt (EksBlowfish) for [sa_bcrypt_hash] /
    [sa_bcrypt_verify].  Semantics mirror sci
    [src/runtime/sa_crypto.zig] (libxcrypt [crypt_r] /
    [crypt_gensalt_rn]) and [sa_std/crypto/crypto.sai]: 60-char
    [$2b$] hashes, cost 4..31, status codes 0 ok / 1 invalid /
    6 io / 8 unsupported / 9 truncated.  This module never returns
    8 (it replaces the missing-libcrypt path); pointer, cap and
    out_len handling stays with the caller.  See
    [docs/BCRYPT_BATCH.md] for merge points and test vectors. *)

val status_ok : int
val status_invalid : int
val status_io : int
val status_unsupported : int
val status_truncated : int

(** Deterministic [$2b$] hash with a caller-supplied 16-byte salt.
    [Error 1] when cost is outside 4..31 or salt is not 16 bytes.
    For tests and ASM differential vectors. *)
val hash_with_salt :
  pw:string -> cost:int -> salt:string -> (string, int) result

(** [sa_bcrypt_hash] core: random 16-byte salt from [/dev/urandom]
    ([Error 6] if unavailable), 60-char [$2b$] result.
    [Error 1] when cost is outside 4..31.  Password bytes after the
    first NUL are ignored (C-string semantics), as in sci. *)
val hash : pw:string -> cost:int -> (string, int) result

(** [sa_bcrypt_verify] core.  [Ok true]/[Ok false] is status 0 with
    the match flag; [Error 1] when the stored hash is not 60 chars
    or lacks the ["$2"] prefix.  A 60-char ["$2..."] hash that
    libcrypt cannot process (unknown minor, cost outside 4..31,
    non-alphabet salt) is [Ok false], matching sci.  [$2x$]
    sign-extension is emulated; [$2a$]/[$2b$]/[$2y$] are identical.
    Comparison is constant-time. *)
val verify : pw:string -> hash:string -> (bool, int) result

(** bcrypt_pbkdf (OpenSSH key KDF): derive [keylen] bytes from
    [pass]/[salt] with [rounds] (>= 1).  [sha512] is supplied by
    the caller to avoid a module cycle. *)
val pbkdf :
  sha512:(string -> string) ->
  pass:string ->
  salt:string ->
  rounds:int ->
  keylen:int ->
  (string, int) result
