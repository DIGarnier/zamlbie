# httpun-ws

The `lib` directory of [httpun-ws](https://github.com/anmonteiro/httpun-ws)
0.2.0, vendored to fix bugs that matter to a public server.

Changes from upstream, each covered by `test/test_frames.ml`:

- `parse.ml`: a connection ending inside a frame header made the parser loop
  forever, blocking its whole domain. Any client could do that to the server.
- `websocket_connection.ml`: of the frames received together, only one was
  handled per read, so the others waited for the peer to send something else.
- `wsd.ml`: closing with a code raised if the connection was already closed.
- `wsd.ml`: `is_idle` and `send_raw`, for frames written straight to the socket.
