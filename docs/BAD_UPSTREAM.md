# Bad-upstream semantics (502/504 class)

Differential GT (relay 66792): a gateway must be able to tell a
bad/truncated upstream (502 class) from a stalled upstream
(504 class). The client is store-and-forward, so the distinction
is carried by the send return code, not by a partial response:

- `sa_http_client_req_send_v2` / async take: `3` = timeout
  (stall: midstall, chunkstall), `6` = io error (garbage status
  line or headers, ICY, non-3-digit or out-of-range status,
  invalid Content-Length / Transfer-Encoding, chunk framing
  errors, EOF/RST before the declared body is complete).
  Neither is retried by the v1 retry wrapper; v1 returns `2`.
- `sa_http_client_req_set_timeout_v2` stores the idle timeout
  and applies it as SO_RCVTIMEO/SO_SNDTIMEO. No timeout is set
  by default (SSE shares the send path).
- Interim 1xx heads (except 101) are skipped; HEAD, 204 and
  304 complete at the head; chunk extensions and trailers are
  accepted, a bare terminal chunk without the final empty line
  is incomplete. The receive buffer grows instead of silently
  truncating large responses.
- `resp_incomplete` is intentionally not a separate API: an
  incomplete upstream never produces a response handle, so the
  gateway answers 502/504 before sending any downstream byte.

## stream_abort

`sa_http_server_resp_stream_abort(resp)` and
`sa_http_server_resp_stream_abort_v2(resp)` (extension beyond
the sci surface, both routes): mark the stream ended and close
the connection WITHOUT the terminal chunk. Use after head or
partial body has been flushed and the upstream then fails, so
downstream sees a truncated chunked body instead of a
fake-complete one. If nothing has been flushed yet, answer
502/504 instead of aborting. Invalid handle: v1 `2`, v2 `5`;
already ended: `2`.

Keepalive (g_keepalive): HTTP/1.1 defaults to keep-alive
unless Connection: close; HTTP/1.0 only with
Connection: keep-alive; chunked request bodies force close.
Framed responses (resp_send, send_head, send_file full,
chunked stream_end) carry Connection: keep-alive and leave
the fd open; req_free pools the connection (cap 16) and the
next accept polls pool + listener, so a second request on
the same downstream connection gets a second response.
Close-negotiated responses close immediately as before.
Raw stream flush without framing and stream_abort always
close. Interp retains pipelined leftover bytes; ASM
sequential reuse only (pipelined over-read forces close).
