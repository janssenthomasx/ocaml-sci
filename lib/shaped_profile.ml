(* tls_shaped H1 profile descriptor draft.  See shaped_profile.mli
   and README.md.  Pure, self-contained, stdlib only. *)

let status_ok = 0
let status_unsupported = -1
let status_no_memory = -12
let status_invalid = -22
let status_io = -5
let status_tls_verify = -100

type profile = {
  preset : string option;
  alpn : string list option;
  ciphersuites : string option;
  ciphers : string option;
  groups : string option;
  sigalgs : string option;
  min_version : string option;
  max_version : string option;
  ca_file : string option;
  ca_pem : string option;
  sni : string option;
  verify_host : string option;
  cert_file : string option;
  key_file : string option;
  insecure_skip_verify : bool;
  session : string option;
  grease : bool;
  timeout_ms : int option;
    (* ocaml-sci extension beyond sci (like preset bun): socket
       timeout for handshake + read/write in milliseconds;
       None or 0 = default 15000, valid range 0..600000. *)
}

type descriptor = profile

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
    (* ocaml-sci extension beyond sci: preset [bun] (Bun fetch /
       BoringSSL ClientHello shape, muse 58914 / lion 58925). *)
  e_timeout_ms : int;
    (* Resolved socket timeout: 15000 unless timeout_ms given
       and non-zero. *)
}

type resolve_result = Resolved of effective | Failed of int

let empty_profile =
  { preset = None; alpn = None; ciphersuites = None; ciphers = None;
    groups = None; sigalgs = None; min_version = None;
    max_version = None; ca_file = None; ca_pem = None; sni = None;
    verify_host = None; cert_file = None; key_file = None;
    insecure_skip_verify = false; session = None; grease = false;
    timeout_ms = None }

let default_effective =
  { e_alpn = []; e_ciphersuites = None; e_ciphers = None;
    e_groups = None; e_sigalgs = None; e_min_version = None;
    e_max_version = None; e_ca_file = None; e_ca_pem = None;
    e_sni = None; e_verify_host = None; e_cert_file = None;
    e_key_file = None; e_insecure_skip_verify = false;
    e_session_der = None; e_bun = false; e_timeout_ms = 15000 }

let known_keys =
  [ "preset"; "alpn"; "ciphersuites"; "ciphers"; "groups"; "sigalgs";
    "min_version"; "max_version"; "ca_file"; "ca_pem"; "sni";
    "verify_host"; "cert_file"; "key_file"; "insecure_skip_verify";
    "session"; "grease"; "timeout_ms" ]

(* ---- presets: verbatim from sa_tls_shaped_profile.zig ---- *)

let tls13_suites =
  "TLS_AES_128_GCM_SHA256:TLS_AES_256_GCM_SHA384:\
   TLS_CHACHA20_POLY1305_SHA256"

let browser_sigalgs =
  "ecdsa_secp256r1_sha256:rsa_pss_rsae_sha256:rsa_pkcs1_sha256:\
   ecdsa_secp384r1_sha384:rsa_pss_rsae_sha384:rsa_pkcs1_sha384:\
   rsa_pss_rsae_sha512:rsa_pkcs1_sha512"

let preset_effective = function
  | "chrome" ->
      Some
        { default_effective with
          e_alpn = [ "h2"; "http/1.1" ];
          e_ciphersuites = Some tls13_suites;
          e_ciphers =
            Some
              "ECDHE-ECDSA-AES128-GCM-SHA256:ECDHE-RSA-AES128-GCM-SHA256:\
               ECDHE-ECDSA-AES256-GCM-SHA384:ECDHE-RSA-AES256-GCM-SHA384:\
               ECDHE-ECDSA-CHACHA20-POLY1305:ECDHE-RSA-CHACHA20-POLY1305:\
               ECDHE-RSA-AES128-SHA:ECDHE-RSA-AES256-SHA:\
               AES128-GCM-SHA256:AES256-GCM-SHA384:AES128-SHA:AES256-SHA";
          e_groups = Some "X25519:P-256:P-384";
          e_sigalgs = Some browser_sigalgs }
  | "firefox" ->
      Some
        { default_effective with
          e_alpn = [ "h2"; "http/1.1" ];
          e_ciphersuites = Some tls13_suites;
          e_ciphers =
            Some
              "ECDHE-ECDSA-AES128-GCM-SHA256:ECDHE-RSA-AES128-GCM-SHA256:\
               ECDHE-ECDSA-CHACHA20-POLY1305:ECDHE-RSA-CHACHA20-POLY1305:\
               ECDHE-ECDSA-AES256-GCM-SHA384:ECDHE-RSA-AES256-GCM-SHA384:\
               ECDHE-ECDSA-AES256-SHA:ECDHE-RSA-AES256-SHA:\
               ECDHE-ECDSA-AES128-SHA:ECDHE-RSA-AES128-SHA";
          e_groups = Some "X25519:P-256:P-384:P-521:ffdhe2048:ffdhe3072";
          e_sigalgs = Some browser_sigalgs }
  | "safari" ->
      Some
        { default_effective with
          e_alpn = [ "h2"; "http/1.1" ];
          e_ciphersuites = Some tls13_suites;
          e_ciphers =
            Some
              "ECDHE-ECDSA-AES256-GCM-SHA384:ECDHE-ECDSA-AES128-GCM-SHA256:\
               ECDHE-RSA-AES256-GCM-SHA384:ECDHE-RSA-AES128-GCM-SHA256:\
               ECDHE-ECDSA-CHACHA20-POLY1305:ECDHE-RSA-CHACHA20-POLY1305:\
               ECDHE-RSA-AES256-SHA:ECDHE-RSA-AES128-SHA:\
               ECDHE-ECDSA-AES256-SHA:ECDHE-ECDSA-AES128-SHA:\
               AES256-GCM-SHA384:AES128-GCM-SHA256:AES256-SHA:AES128-SHA";
          e_groups = Some "X25519:P-256:P-384:P-521";
          e_sigalgs = Some browser_sigalgs }
  | "go" ->
      Some
        { default_effective with
          e_alpn = [];
          e_ciphersuites = Some tls13_suites;
          e_ciphers =
            Some
              "ECDHE-ECDSA-AES128-GCM-SHA256:ECDHE-RSA-AES128-GCM-SHA256:\
               ECDHE-ECDSA-AES256-GCM-SHA384:ECDHE-RSA-AES256-GCM-SHA384:\
               ECDHE-ECDSA-CHACHA20-POLY1305:ECDHE-RSA-CHACHA20-POLY1305:\
               ECDHE-RSA-AES128-SHA256:ECDHE-ECDSA-AES128-SHA256:\
               ECDHE-RSA-AES128-SHA:ECDHE-ECDSA-AES128-SHA:\
               ECDHE-RSA-AES256-SHA:ECDHE-ECDSA-AES256-SHA";
          e_groups = Some "X25519:P-256:P-384:P-521";
          e_sigalgs =
            Some
              "ecdsa_secp256r1_sha256:ecdsa_secp384r1_sha384:\
               ecdsa_secp521r1_sha512:rsa_pss_rsae_sha256:\
               rsa_pss_rsae_sha384:rsa_pss_rsae_sha512:\
               rsa_pkcs1_sha256:rsa_pkcs1_sha384:rsa_pkcs1_sha512" }
  | "bun" ->
      (* Bun 1.4.4 fetch ClientHello, captured locally against a raw
         TCP listener (2026-12-17): BoringSSL defaults via uSockets
         (Bun sets no ssl_ciphers/groups/sigalgs for fetch; ALPN
         http/1.1 only, no h2).  Wire order preserved: suites
         1301/1302/1303 then TLS<=1.2 c02b c02f c02c c030 cca9 cca8
         c009 c013 c00a c014 009c 009d 002f 0035; groups
         X25519MLKEM768(0x11ec)/X25519/P-256/P-384 with key_shares
         for 11ec (1184B ML-KEM-768 ek + 32B X25519) and X25519;
         sigalgs 0403 0804 0401 0503 0805 0501 0806 0601 0807 0603
         0201.  Extension set/order and the TLS1.2 version offer are
         hello-construction shaping (see interp tls13_handshake bun
         mode), not expressible in Effective. *)
      Some
        { default_effective with
          e_alpn = [ "http/1.1" ];
          e_ciphersuites = Some tls13_suites;
          e_ciphers =
            Some
              "ECDHE-ECDSA-AES128-GCM-SHA256:ECDHE-RSA-AES128-GCM-SHA256:\
               ECDHE-ECDSA-AES256-GCM-SHA384:ECDHE-RSA-AES256-GCM-SHA384:\
               ECDHE-ECDSA-CHACHA20-POLY1305:ECDHE-RSA-CHACHA20-POLY1305:\
               ECDHE-ECDSA-AES128-SHA:ECDHE-RSA-AES128-SHA:\
               ECDHE-ECDSA-AES256-SHA:ECDHE-RSA-AES256-SHA:\
               AES128-GCM-SHA256:AES256-GCM-SHA384:AES128-SHA:AES256-SHA";
          e_groups = Some "X25519MLKEM768:X25519:P-256:P-384";
          e_sigalgs =
            Some
              "ecdsa_secp256r1_sha256:rsa_pss_rsae_sha256:rsa_pkcs1_sha256:\
               ecdsa_secp384r1_sha384:rsa_pss_rsae_sha384:rsa_pkcs1_sha384:\
               rsa_pss_rsae_sha512:rsa_pkcs1_sha512:ed25519:\
               ecdsa_secp521r1_sha512:rsa_pkcs1_sha1";
          e_bun = true }
  | "default" -> Some default_effective
  | _ -> None

let version_const = function
  | "1.0" -> Some 0x0301
  | "1.1" -> Some 0x0302
  | "1.2" -> Some 0x0303
  | "1.3" -> Some 0x0304
  | _ -> None

(* ---- minimal strict JSON parser (document -> value) ----
   Only what profile documents need, but grammar-complete so that
   unknown-key values and wrong-typed values are still required to
   be syntactically valid JSON before being rejected, as with
   Zig std.json.  Numbers are kept as text: no profile key accepts
   a number, so their value never matters, only their validity. *)

type json =
  | JNull
  | JBool of bool
  | JNum of string
  | JStr of string
  | JArr of json list
  | JObj of (string * json) list

exception Bad_json

let parse_json (s : string) : json option =
  let n = String.length s in
  let i = ref 0 in
  let peek () = if !i < n then s.[!i] else '\000' in
  let skip_ws () =
    while
      !i < n
      && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n' || s.[!i] = '\r')
    do
      incr i
    done
  in
  let expect c = if peek () = c then incr i else raise Bad_json in
  let literal lit v =
    let m = String.length lit in
    if !i + m <= n && String.sub s !i m = lit then begin
      i := !i + m;
      v
    end
    else raise Bad_json
  in
  let add_utf8 buf cp =
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
    end
    else if cp < 0x10000 then begin
      Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
    end
    else begin
      Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
    end
  in
  (* Validate one raw UTF-8 sequence at [!i] (lead byte >= 0x80) and
     copy it verbatim; reject overlong forms, surrogates, > U+10FFFF. *)
  let copy_utf8 buf =
    let b0 = Char.code s.[!i] in
    let cont k =
      if !i + k >= n then raise Bad_json;
      let b = Char.code s.[!i + k] in
      if b land 0xc0 <> 0x80 then raise Bad_json;
      b land 0x3f
    in
    let len, cp =
      if b0 >= 0xc2 && b0 <= 0xdf then (2, ((b0 land 0x1f) lsl 6) lor cont 1)
      else if b0 >= 0xe0 && b0 <= 0xef then
        (3, ((b0 land 0x0f) lsl 12) lor (cont 1 lsl 6) lor cont 2)
      else if b0 >= 0xf0 && b0 <= 0xf4 then
        ( 4,
          ((b0 land 0x07) lsl 18) lor (cont 1 lsl 12) lor (cont 2 lsl 6)
          lor cont 3 )
      else raise Bad_json
    in
    if
      (len = 3 && cp < 0x800)
      || (len = 4 && cp < 0x10000)
      || (cp >= 0xd800 && cp <= 0xdfff)
      || cp > 0x10ffff
    then raise Bad_json;
    Buffer.add_substring buf s !i len;
    i := !i + len
  in
  let parse_string () : string =
    expect '"';
    let buf = Buffer.create 32 in
    let hex4 () =
      if !i + 4 > n then raise Bad_json;
      let v = ref 0 in
      for k = 0 to 3 do
        let c = s.[!i + k] in
        let d =
          if c >= '0' && c <= '9' then Char.code c - Char.code '0'
          else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
          else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
          else raise Bad_json
        in
        v := (!v * 16) + d
      done;
      i := !i + 4;
      !v
    in
    let rec loop () =
      if !i >= n then raise Bad_json;
      let c = s.[!i] in
      if c = '"' then incr i
      else if c = '\\' then begin
        incr i;
        if !i >= n then raise Bad_json;
        let e = s.[!i] in
        incr i;
        (match e with
         | '"' -> Buffer.add_char buf '"'
         | '\\' -> Buffer.add_char buf '\\'
         | '/' -> Buffer.add_char buf '/'
         | 'b' -> Buffer.add_char buf '\b'
         | 'f' -> Buffer.add_char buf '\012'
         | 'n' -> Buffer.add_char buf '\n'
         | 'r' -> Buffer.add_char buf '\r'
         | 't' -> Buffer.add_char buf '\t'
         | 'u' ->
             let cp = hex4 () in
             if cp >= 0xd800 && cp <= 0xdbff then begin
               if !i + 1 < n && s.[!i] = '\\' && s.[!i + 1] = 'u' then begin
                 i := !i + 2;
                 let lo = hex4 () in
                 if lo >= 0xdc00 && lo <= 0xdfff then
                   add_utf8 buf (0x10000 + ((cp - 0xd800) lsl 10) + (lo - 0xdc00))
                 else raise Bad_json
               end
               else raise Bad_json
             end
             else if cp >= 0xdc00 && cp <= 0xdfff then raise Bad_json
             else add_utf8 buf cp
         | _ -> raise Bad_json);
        loop ()
      end
      else if Char.code c < 0x20 then raise Bad_json
      else if Char.code c < 0x80 then begin
        Buffer.add_char buf c;
        incr i;
        loop ()
      end
      else begin
        copy_utf8 buf;
        loop ()
      end
    in
    loop ();
    Buffer.contents buf
  in
  let parse_number () : json =
    let start = !i in
    if peek () = '-' then incr i;
    (if peek () = '0' then incr i
     else if peek () >= '1' && peek () <= '9' then
       while peek () >= '0' && peek () <= '9' do
         incr i
       done
     else raise Bad_json);
    if peek () = '.' then begin
      incr i;
      if not (peek () >= '0' && peek () <= '9') then raise Bad_json;
      while peek () >= '0' && peek () <= '9' do
        incr i
      done
    end;
    if peek () = 'e' || peek () = 'E' then begin
      incr i;
      if peek () = '+' || peek () = '-' then incr i;
      if not (peek () >= '0' && peek () <= '9') then raise Bad_json;
      while peek () >= '0' && peek () <= '9' do
        incr i
      done
    end;
    JNum (String.sub s start (!i - start))
  in
  let rec value depth : json =
    if depth > 128 then raise Bad_json;
    skip_ws ();
    match peek () with
    | '{' ->
        incr i;
        skip_ws ();
        if peek () = '}' then begin
          incr i;
          JObj []
        end
        else begin
          let rec members acc =
            skip_ws ();
            let k = parse_string () in
            skip_ws ();
            expect ':';
            let v = value (depth + 1) in
            skip_ws ();
            if peek () = ',' then begin
              incr i;
              members ((k, v) :: acc)
            end
            else if peek () = '}' then begin
              incr i;
              List.rev ((k, v) :: acc)
            end
            else raise Bad_json
          in
          JObj (members [])
        end
    | '[' ->
        incr i;
        skip_ws ();
        if peek () = ']' then begin
          incr i;
          JArr []
        end
        else begin
          let rec elems acc =
            let v = value (depth + 1) in
            skip_ws ();
            if peek () = ',' then begin
              incr i;
              elems (v :: acc)
            end
            else if peek () = ']' then begin
              incr i;
              List.rev (v :: acc)
            end
            else raise Bad_json
          in
          JArr (elems [])
        end
    | '"' -> JStr (parse_string ())
    | 't' -> literal "true" (JBool true)
    | 'f' -> literal "false" (JBool false)
    | 'n' -> literal "null" JNull
    | '-' | '0' .. '9' -> parse_number ()
    | _ -> raise Bad_json
  in
  try
    let v = value 0 in
    skip_ws ();
    if !i <> n then None else Some v
  with Bad_json -> None

(* ---- document -> profile (typed fields, unknown keys rejected) ---- *)

let parse_profile (doc : string) : (profile, int) result =
  match parse_json doc with
  | Some (JObj members) ->
      (* duplicate keys: last wins, as in interp's json parser *)
      let get k =
        List.fold_left
          (fun acc (k', v) -> if k' = k then Some v else acc)
          None members
      in
      let unknown =
        List.exists (fun (k, _) -> not (List.mem k known_keys)) members
      in
      if unknown then Error status_invalid
      else begin
        let bad = ref false in
        let str_opt k =
          match get k with
          | None | Some JNull -> None
          | Some (JStr v) -> Some v
          | Some (JBool _ | JNum _ | JArr _ | JObj _) ->
              bad := true;
              None
        in
        let bool_req k =
          match get k with
          | None -> false
          | Some (JBool b) -> b
          | Some (JNull | JNum _ | JStr _ | JArr _ | JObj _) ->
              (* includes JNull: sci fields are non-optional bool *)
              bad := true;
              false
        in
        let alpn =
          match get "alpn" with
          | None | Some JNull -> None
          | Some (JArr elems) ->
              let strs =
                List.map
                  (function
                    | JStr v -> v
                    | JNull | JBool _ | JNum _ | JArr _ | JObj _ ->
                        bad := true;
                        "")
                  elems
              in
              Some strs
          | Some (JBool _ | JNum _ | JStr _ | JObj _) ->
              bad := true;
              None
        in
        let timeout_ms =
          match get "timeout_ms" with
          | None | Some JNull -> None
          | Some (JNum text) ->
              (* integer milliseconds only: no sign, fraction or
                 exponent; range 0..600000 (0 = default) *)
              let digits =
                String.length text > 0
                && (let ok = ref true in
                    String.iter
                      (fun c -> if c < '0' || c > '9' then ok := false)
                      text;
                    !ok)
              in
              (match if digits then int_of_string_opt text else None with
               | Some v when v <= 600000 -> Some v
               | _ ->
                   bad := true;
                   None)
          | Some (JBool _ | JStr _ | JArr _ | JObj _) ->
              bad := true;
              None
        in
        let p =
          { preset = str_opt "preset";
            alpn;
            ciphersuites = str_opt "ciphersuites";
            ciphers = str_opt "ciphers";
            groups = str_opt "groups";
            sigalgs = str_opt "sigalgs";
            min_version = str_opt "min_version";
            max_version = str_opt "max_version";
            ca_file = str_opt "ca_file";
            ca_pem = str_opt "ca_pem";
            sni = str_opt "sni";
            verify_host = str_opt "verify_host";
            cert_file = str_opt "cert_file";
            key_file = str_opt "key_file";
            insecure_skip_verify = bool_req "insecure_skip_verify";
            session = str_opt "session";
            grease = bool_req "grease"; timeout_ms }
        in
        if !bad then Error status_invalid else Ok p
      end
  | Some (JNull | JBool _ | JNum _ | JStr _ | JArr _) | None ->
      Error status_invalid

(* ---- session base64: std.base64.standard.decoderWithIgnore ---- *)

let decode_session (v : string) : string option =
  let kept =
    String.concat ""
      (List.map
         (fun c ->
           if c = ' ' || c = '\t' || c = '\r' || c = '\n' then ""
           else String.make 1 c)
         (List.init (String.length v) (String.get v)))
  in
  let m = String.length kept in
  if m = 0 || m mod 4 <> 0 then None
  else begin
    let sextet c =
      if c >= 'A' && c <= 'Z' then Char.code c - Char.code 'A'
      else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 26
      else if c >= '0' && c <= '9' then Char.code c - Char.code '0' + 52
      else if c = '+' then 62
      else if c = '/' then 63
      else -1
    in
    let pad =
      if kept.[m - 1] = '=' then if kept.[m - 2] = '=' then 2 else 1
      else 0
    in
    let buf = Buffer.create (m / 4 * 3) in
    let bad = ref false in
    let g = ref 0 in
    while !g < m && not !bad do
      let last = !g + 4 = m in
      let vals =
        Array.init 4 (fun k ->
            let c = kept.[!g + k] in
            if c = '=' then
              if last && k >= 4 - pad then 0
              else begin
                bad := true;
                0
              end
            else begin
              let x = sextet c in
              if x < 0 then bad := true;
              x
            end)
      in
      if not !bad then begin
        let triple =
          (vals.(0) lsl 18) lor (vals.(1) lsl 12) lor (vals.(2) lsl 6)
          lor vals.(3)
        in
        let emit = if last then 3 - pad else 3 in
        if emit >= 1 then Buffer.add_char buf (Char.chr (triple lsr 16));
        if emit >= 2 then
          Buffer.add_char buf (Char.chr ((triple lsr 8) land 0xff));
        if emit >= 3 then Buffer.add_char buf (Char.chr (triple land 0xff))
      end;
      g := !g + 4
    done;
    if !bad then None
    else
      let out = Buffer.contents buf in
      if out = "" then None else Some out
  end

(* ---- effective_of_profile: sci effectiveFromProfile, fault order
   preserved exactly ---- *)

let effective_of_profile (p : profile) : resolve_result =
  if p.grease then Failed status_unsupported
  else begin
    let base =
      match p.preset with
      | None -> Some default_effective
      | Some name -> preset_effective name
    in
    match base with
    | None -> Failed status_invalid
    | Some eff ->
        let eff =
          match p.alpn with
          | Some v -> { eff with e_alpn = v }
          | None -> eff
        in
        let eff =
          match p.ciphersuites with
          | Some v -> { eff with e_ciphersuites = Some v }
          | None -> eff
        in
        let eff =
          match p.ciphers with
          | Some v -> { eff with e_ciphers = Some v }
          | None -> eff
        in
        let eff =
          match p.groups with
          | Some v -> { eff with e_groups = Some v }
          | None -> eff
        in
        let eff =
          match p.sigalgs with
          | Some v -> { eff with e_sigalgs = Some v }
          | None -> eff
        in
        let version_ok v =
          match v with None -> true | Some s -> version_const s <> None
        in
        if not (version_ok p.min_version) then Failed status_invalid
        else if not (version_ok p.max_version) then Failed status_invalid
        else begin
          let eff =
            { eff with
              e_min_version =
                (match p.min_version with
                 | Some _ as v -> v
                 | None -> eff.e_min_version);
              e_max_version =
                (match p.max_version with
                 | Some _ as v -> v
                 | None -> eff.e_max_version);
              e_ca_file =
                (match p.ca_file with
                 | Some _ as v -> v
                 | None -> eff.e_ca_file);
              e_ca_pem =
                (match p.ca_pem with
                 | Some _ as v -> v
                 | None -> eff.e_ca_pem) }
          in
          if eff.e_ca_file <> None && eff.e_ca_pem <> None then
            Failed status_invalid
          else if p.sni = Some "" || p.verify_host = Some "" then
            Failed status_invalid
          else begin
            let eff =
              { eff with
                e_sni =
                  (match p.sni with Some _ as v -> v | None -> eff.e_sni);
                e_verify_host =
                  (match p.verify_host with
                   | Some _ as v -> v
                   | None -> eff.e_verify_host);
                e_cert_file =
                  (match p.cert_file with
                   | Some _ as v -> v
                   | None -> eff.e_cert_file);
                e_key_file =
                  (match p.key_file with
                   | Some _ as v -> v
                   | None -> eff.e_key_file) }
            in
            if (eff.e_cert_file = None) <> (eff.e_key_file = None) then
              Failed status_invalid
            else begin
              let eff =
                { eff with
                  e_insecure_skip_verify = p.insecure_skip_verify;
                  e_timeout_ms =
                    (match p.timeout_ms with
                     | Some v when v > 0 -> v
                     | _ -> eff.e_timeout_ms) }
              in
              match p.session with
              | None -> Resolved eff
              | Some v -> (
                  match decode_session v with
                  | None -> Failed status_invalid
                  | Some der -> Resolved { eff with e_session_der = Some der })
            end
          end
        end
  end

let resolve (doc : string) : resolve_result =
  if doc = "" then Resolved default_effective
  else
    match parse_profile doc with
    | Error code -> Failed code
    | Ok p -> effective_of_profile p

let check (doc : string) : int =
  match resolve doc with Resolved _ -> status_ok | Failed code -> code

(* ---- layer-2 helpers (not part of resolve; see .mli) ---- *)

let validate_alpn_wire (alpn : string list) : int =
  let total = List.fold_left (fun a p -> a + 1 + String.length p) 0 alpn in
  if
    List.exists (fun p -> p = "" || String.length p > 255) alpn
    || total > 512
  then status_invalid
  else status_ok

let split_colon_list (v : string) : string list =
  List.filter (fun x -> x <> "") (String.split_on_char ':' v)
