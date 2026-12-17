(** ML-KEM-768 (FIPS 203) pure OCaml, for the X25519MLKEM768 TLS
    hybrid group (0x11ec) advertised by the tls_shaped "bun" preset
    (Bun fetch / BoringSSL default).  Self-contained: Keccak-f[1600],
    SHA3-256/512, SHAKE128/256, NTT-domain K-PKE.  No constant-time
    claims: this is a correctness-first implementation matching the
    rest of the native TLS client (interp).  The ASM route emits the
    same hybrid share from a native ML-KEM-768 core in emit_asm.ml
    (.Lmk_keygen/.Lmk_decaps, same FIPS 203 section 7 checks). *)

val sha3_256 : string -> string
val sha3_512 : string -> string
val shake128 : string -> int -> string
(** [shake128 input out_len] *)

val shake256 : string -> int -> string

val ek_len : int
(** 1184: encapsulation key (client key_share payload minus the
    trailing 32-byte X25519 share). *)

val dk_len : int
(** 2400: decapsulation key. *)

val ct_len : int
(** 1088: ciphertext (server key_share payload minus X25519). *)

val keygen : d:string -> z:string -> string * string
(** [keygen ~d ~z] is FIPS 203 ML-KEM.KeyGen_internal with 32-byte
    seeds [d] and [z]; returns [(ek, dk)].  Raises [Invalid_argument]
    on wrong seed lengths. *)

val encaps : ek:string -> m:string -> string * string
(** [encaps ~ek ~m] is ML-KEM.Encaps_internal with 32-byte [m];
    returns [(shared_secret, ciphertext)].  Exposed for tests and
    for a future server side; the TLS client only decapsulates.
    Raises [Invalid_argument] on the FIPS 203 section 7.1 ek
    modulus check (a t-hat coefficient >= q). *)

val decaps : dk:string -> ct:string -> string
(** [decaps ~dk ~ct] is ML-KEM.Decaps (FO transform with implicit
    rejection): a bad ciphertext still returns a 32-byte shared
    secret.  Raises [Invalid_argument] on the FIPS 203 section 7.2
    dk hash check (stored h <> H(ek)). *)
