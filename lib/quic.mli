type probe = {
  ngtcp2 : bool;
  nghttp3 : bool;
  gnutls : bool;
  reason : string;
}

val probe : unit -> probe
val capabilities_json : unit -> string
