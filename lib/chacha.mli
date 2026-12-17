(** ChaCha20-Poly1305 AEAD (RFC 8439), pure OCaml.

    Used by the TLS 1.3 client for TLS_CHACHA20_POLY1305_SHA256
    (0x1303).  Not constant-time; same caveat as the other native
    crypto cores in this tree. *)

val aead_encrypt :
  key:string -> nonce:string -> aad:string -> string -> string * string
(** [aead_encrypt ~key ~nonce ~aad plaintext] is [(ciphertext, tag)]
    with a 32-byte [key], 12-byte [nonce] and 16-byte [tag].
    Raises [Invalid_argument] on bad key/nonce lengths. *)

val aead_decrypt :
  key:string -> nonce:string -> aad:string -> string -> string * string
(** [aead_decrypt ~key ~nonce ~aad ciphertext] is [(plaintext, tag)]
    where [tag] is the expected authentication tag, mirroring the
    AES-GCM helper convention in the interpreter: the caller compares
    [tag] against the received tag. *)
