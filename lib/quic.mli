type probe = {
  ngtcp2 : bool;
  nghttp3 : bool;
  gnutls : bool;
  reason : string;
}

val probe : unit -> probe
val supported : unit -> bool
val capabilities_json : unit -> string
val endpoint_create_c : unit -> int64 * int
val endpoint_destroy_c : int64 -> int
val client_connect_c :
  int64 -> string -> int -> string -> string -> string -> int64 * int
val server_listen_c : int64 -> int -> string -> string -> int
val server_poll_c : int64 -> int -> int
val server_accept_c : int64 -> int64 * int
val conn_poll_c : int64 -> int -> int
val handshake_c : int64 -> int64 * int
val conn_close_c : int64 -> int
val stream_open_c : int64 -> int64 * int
val stream_write_c : int64 -> int64 -> string -> int -> int64 * int
val stream_read_c : int64 -> int64 -> int64 -> int -> string * int * int
val h3_create_c : unit -> int64 * int
val h3_bind_c : int64 -> int64 -> int
val h3_destroy_c : int64 -> int
val h3_submit_request_c :
  int64 -> string -> string -> string -> string -> int64 * int
val h3_next_request_c : int64 -> int64 * int
val h3_request_field_c : int64 -> int64 -> string -> int64 -> string * int * int
val h3_submit_response_c : int64 -> int64 -> int -> string -> int
val h3_response_status_c : int64 -> int64 -> int64 * int
val h3_stream_read_c : int64 -> int64 -> int64 -> int -> string * int * int
