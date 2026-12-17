(** tls_shaped H1: profile descriptor parse + validate layer (
    merged H1).  Pure and self-contained: no I/O, no dialing, no
    connect wiring.  Semantics mirror sci exactly:

    - declaration: [sa_std/net/tls_client.sai] (shaped client section)
    - parse entry: [src/runtime/sa_tls_shaped.zig]
      [sa_std_tls_shaped_connect] / [sa_std_tls_shaped_start_tls] /
      [shapedProfileCheck], all
      [std.json.parseFromSlice(Profile, ..., ignore_unknown_fields=false)]
    - descriptor + preset + validation:
      [src/runtime/sa_tls_shaped_profile.zig]
      ([Profile] / [Effective] / [presetEffective] /
      [effectiveFromProfile] / [versionConst])
    - connect-layer (layer-2) checks that sci only performs while
      applying an [Effective] to OpenSSL:
      [src/runtime/sa_tls_shaped_connect.zig] [doConnectOnStream]

    Input format (verified in sci source, not guessed): the profile
    argument is a JSON document whose top level is an object with the
    keys of {!profile}; an empty byte string (null pointer or zero
    length at the extern boundary) means the default profile and is
    never fed to the JSON parser.  See README.md in this draft
    directory for the full validation matrix and merge plan. *)

val status_ok : int
(** 0, SA_STD_OK. *)

val status_unsupported : int
(** -1, SA_STD_ERR_UNSUPPORTED.  At this layer: [grease:true] only. *)

val status_no_memory : int
(** -12, SA_STD_ERR_NO_MEMORY.  sci can return it while decoding the
    session blob; this pure layer never returns it. *)

val status_invalid : int
(** -22, SA_STD_ERR_INVALID_ARGUMENT: malformed JSON, unknown key,
    wrong JSON type for a key, unknown preset, unknown version
    string, [ca_file]+[ca_pem], empty [sni]/[verify_host],
    [cert_file] xor [key_file], malformed/empty [session] base64. *)

val status_io : int
val status_tls_verify : int
(** -5 / -100.  Connect-layer only (file loads, handshake verify);
    declared here so callers share one constant table.  This layer
    never returns them. *)

(** Raw descriptor, exactly sci [Profile].  Every key is optional in
    the JSON document; a missing key and an explicit JSON [null] are
    equivalent for the [option] fields (Zig optional fields), while
    the two [bool] fields reject [null] (non-optional in sci).
    [alpn] is the only array-valued key; [ciphersuites], [ciphers],
    [groups] and [sigalgs] are single colon-separated strings in
    OpenSSL list syntax, NOT JSON arrays. *)
type profile = {
  preset : string option;
      (** ["chrome"] | ["firefox"] | ["safari"] | ["go"] | ["bun"] |
      ["default"].  ["bun"] is an ocaml-sci extension (not in sci):
      Bun fetch / BoringSSL-default ClientHello as captured from
      Bun 1.4.4, including the X25519MLKEM768 hybrid group. *)
  alpn : string list option;
  ciphersuites : string option;  (** TLS 1.3 suites, colon-separated *)
  ciphers : string option;  (** TLS <= 1.2 ciphers, colon-separated *)
  groups : string option;  (** colon-separated, e.g. ["X25519:P-256"] *)
  sigalgs : string option;  (** colon-separated *)
  min_version : string option;  (** ["1.0"] | ["1.1"] | ["1.2"] | ["1.3"] *)
  max_version : string option;
  ca_file : string option;
      (** Replaces (not extends) the trust store; mutually exclusive
          with [ca_pem]. *)
  ca_pem : string option;
  sni : string option;
      (** SNI sent; absent [verify_host] it is also the name checked. *)
  verify_host : string option;
      (** Certificate name check only; wins over [sni] for checking. *)
  cert_file : string option;  (** Client certificate; both or neither. *)
  key_file : string option;
  insecure_skip_verify : bool;
      (** Default [false]; the only verification bypass. *)
  session : string option;
      (** Base64 DER session blob from
          [sa_std_tls_shaped_session_blob]. *)
  grease : bool;
      (** Default [false]; [true] resolves to {!status_unsupported}. *)
  timeout_ms : int option;
      (** ocaml-sci extension (not in sci, like preset ["bun"]):
      socket timeout in milliseconds for handshake and
      read/write.  [None] or [0] = default 15000; valid range
      0..600000, integer JSON number only. *)
}

type descriptor = profile

(** Resolved descriptor, exactly sci [Effective]: preset expanded,
    explicit keys overriding preset fields wholesale, [session]
    already base64-decoded to DER bytes, [preset]/[grease] gone.
    [alpn = []] means "send no ALPN extension" (preset [go], preset
    [default], no preset, or an explicit ["alpn":[]] override). *)
type effective = {
  e_alpn : string list;
  e_ciphersuites : string option;
  e_ciphers : string option;
  e_groups : string option;
  e_sigalgs : string option;
  e_min_version : string option;
  e_max_version : string option;
  e_ca_file : string option;
  e_ca_pem : string option;
  e_sni : string option;
  e_verify_host : string option;
  e_cert_file : string option;
  e_key_file : string option;
  e_insecure_skip_verify : bool;
  e_session_der : string option;
  e_bun : bool;
  (** True only from preset ["bun"]; connect layer uses it for the
      17-cipher hello list and BoringSSL extension order. *)
  e_timeout_ms : int;
  (** Resolved socket timeout in milliseconds (15000 default). *)
}

type resolve_result = Resolved of effective | Failed of int
(** sci [ResolveResult]: [Failed] carries the extern status code. *)

val empty_profile : profile
val default_effective : effective
(** [default_effective] is what an empty profile document, ["{}"]
    and [{"preset":"default"}] all resolve to. *)

val known_keys : string list
(** The 18 accepted JSON keys, in sci [Profile] field order.
    Any other key is rejected with {!status_invalid}. *)

val tls13_suites : string
(** sci [TLS13_SUITES], shared by all four named presets. *)

val browser_sigalgs : string
(** sci [BROWSER_SIGALGS], shared by chrome/firefox/safari. *)

val preset_effective : string -> effective option
(** sci [presetEffective]: [None] for an unknown preset name;
    [Some default_effective] for ["default"].  Presets set only
    [alpn]/[ciphersuites]/[ciphers]/[groups]/[sigalgs]. *)

val version_const : string -> int option
(** sci [versionConst]: ["1.0"]->[0x0301], ["1.1"]->[0x0302],
    ["1.2"]->[0x0303], ["1.3"]->[0x0304], anything else [None].
    Note sci does NOT check [min_version <= max_version]. *)

val parse_profile : string -> (profile, int) result
(** Parse one non-empty profile JSON document.  [Error (-22)] on
    malformed JSON, a non-object top level, an unknown key, or a
    value whose JSON type does not match the key (including [null]
    for the two bool keys and non-string [alpn] elements).
    Duplicate keys: last wins (matches interp's JSON parser; sci
    leaves Zig's default in place -- see README open questions).
    The empty string is [Error (-22)] here: emptiness is handled
    one level up, exactly as in sci, where only a zero-length
    profile bypasses the parser.  A whitespace-only document is
    therefore invalid, not default. *)

val effective_of_profile : profile -> resolve_result
(** sci [effectiveFromProfile], including its fault precedence:
    [grease] (-1) is reported before an unknown preset (-22);
    then version strings, [ca_file]/[ca_pem] conflict, empty
    [sni]/[verify_host], [cert_file]/[key_file] pairing, and
    finally [session] base64 (whitespace [space/tab/CR/LF] ignored,
    standard alphabet with padding; decoding to zero bytes is
    invalid).  Deliberately NOT validated here, because sci does
    not validate them at this layer: cipher/group/sigalg names,
    empty [ca_file]/[ca_pem]/[cert_file]/[key_file] strings,
    [min_version > max_version], and ALPN element shape (see
    {!validate_alpn_wire}).  Those fail later, at connect. *)

val resolve : string -> resolve_result
(** Full descriptor pipeline as in sci connect/start_tls and
    [shapedProfileCheck]: [""] resolves to [Resolved default_effective];
    anything else is [parse_profile] then [effective_of_profile]. *)

val check : string -> int
(** sci [shapedProfileCheck]: {!status_ok} or the status [resolve]
    would fail with, without dialing. *)

val validate_alpn_wire : string list -> int
(** Layer-2 helper, NOT part of [resolve]: the ALPN checks sci
    performs in [doConnectOnStream] while building the wire list
    (each protocol 1..255 bytes, total wire form <= 512 bytes).
    Returns {!status_ok} or {!status_invalid}.  A profile can pass
    {!check} and still fail this; merge code that wants fail-fast
    behaviour may call it explicitly, knowing that is stricter
    than sci's pre-dial validation. *)

val split_colon_list : string -> string list
(** Split an OpenSSL colon list ([ciphersuites]/[ciphers]/[groups]/
    [sigalgs]) for mapping onto the existing TLS client.  Empty
    segments are dropped, so [""] splits to [[]]; note sci passes
    the string to OpenSSL verbatim, where [""] is an error at
    connect -- callers must not let the [[]] case silently mean
    "default". *)
