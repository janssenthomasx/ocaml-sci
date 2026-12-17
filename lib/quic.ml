(* QUIC/HTTP3 loader probe (QI0).  The protocol machine lands in
   QI1/QI2; until then supported stays false and capabilities report
   the real library state plus an install hint when a library is
   missing, mirroring sci's dlopen semantics. *)

external probe_c : unit -> string = "sa_quic_probe_c"

type probe = {
  ngtcp2 : bool;
  nghttp3 : bool;
  gnutls : bool;
  reason : string;
}

let probe () =
  let s = probe_c () in
  match String.split_on_char ',' s with
  | a :: b :: c :: rest ->
      { ngtcp2 = a = "1";
        nghttp3 = b = "1";
        gnutls = c = "1";
        reason = String.concat "," rest }
  | _ ->
      { ngtcp2 = false; nghttp3 = false; gnutls = false;
        reason = "quic loader probe failed" }

let bool_json b = if b then "true" else "false"

let capabilities_json () =
  let p = probe () in
  Printf.sprintf
    "{\"module\":\"quic\",\"supported\":false,\"ngtcp2\":%s,\"nghttp3\":%s,\"gnutls\":%s,\"openssl\":false,\"alpn\":[\"h3\"],\"protocolMachine\":false,\"reason\":\"%s\"}"
    (bool_json p.ngtcp2) (bool_json p.nghttp3) (bool_json p.gnutls) p.reason
