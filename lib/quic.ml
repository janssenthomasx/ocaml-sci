(* QUIC/HTTP3 (QI1/QI2): dlopen ngtcp2 + GnuTLS crypto backend +
   nghttp3 protocol machine in quic_stubs.c, mirroring sci sa_quic.
   Missing libraries report supported=false and constructors return
   -1; capabilities_json names the missing library and apt package. *)

external probe_c : unit -> string = "sa_quic_probe_c"
external supported_c : unit -> bool = "sa_quic_supported_c"
external endpoint_create_c : unit -> int64 * int = "sa_quic_endpoint_create_c"
external endpoint_destroy_c : int64 -> int = "sa_quic_endpoint_destroy_c"
external client_connect_c :
  int64 -> string -> int -> string -> string -> string -> int64 * int
  = "sa_quic_client_connect_bc" "sa_quic_client_connect_c"
external server_listen_c : int64 -> int -> string -> string -> int
  = "sa_quic_server_listen_c"
external server_poll_c : int64 -> int -> int = "sa_quic_server_poll_c"
external server_accept_c : int64 -> int64 * int = "sa_quic_server_accept_c"
external conn_poll_c : int64 -> int -> int = "sa_quic_conn_poll_c"
external handshake_c : int64 -> int64 * int = "sa_quic_handshake_c"
external conn_close_c : int64 -> int = "sa_quic_conn_close_c"
external stream_open_c : int64 -> int64 * int = "sa_quic_stream_open_c"
external stream_write_c : int64 -> int64 -> string -> int -> int64 * int
  = "sa_quic_stream_write_c"
external stream_read_c : int64 -> int64 -> int64 -> int -> string * int * int
  = "sa_quic_stream_read_c"
external h3_create_c : unit -> int64 * int = "sa_http3_session_create_c"
external h3_bind_c : int64 -> int64 -> int = "sa_http3_session_bind_c"
external h3_destroy_c : int64 -> int = "sa_http3_session_destroy_c"
external h3_submit_request_c :
  int64 -> string -> string -> string -> string -> int64 * int
  = "sa_http3_submit_request_c"
external h3_next_request_c : int64 -> int64 * int = "sa_http3_next_request_c"
external h3_request_field_c :
  int64 -> int64 -> string -> int64 -> string * int * int
  = "sa_http3_request_field_c"
external h3_submit_response_c : int64 -> int64 -> int -> string -> int
  = "sa_http3_submit_response_c"
external h3_response_status_c : int64 -> int64 -> int64 * int
  = "sa_http3_response_status_c"
external h3_stream_read_c : int64 -> int64 -> int64 -> int -> string * int * int
  = "sa_http3_stream_read_c"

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

let supported () = supported_c ()

let bool_json b = if b then "true" else "false"

let capabilities_json () =
  let p = probe () in
  let sup = p.ngtcp2 && p.nghttp3 && p.gnutls in
  Printf.sprintf
    "{\"module\":\"quic\",\"supported\":%s,\"ngtcp2\":%s,\"nghttp3\":%s,\"gnutls\":%s,\"openssl\":false,\"alpn\":[\"h3\"],\"protocolMachine\":%s,\"reason\":\"%s\"}"
    (bool_json sup) (bool_json p.ngtcp2) (bool_json p.nghttp3)
    (bool_json p.gnutls) (bool_json sup) p.reason
