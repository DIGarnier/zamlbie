# httpun

The `lib` directory of [httpun](https://github.com/anmonteiro/httpun) 0.2.0,
vendored to fix bugs that matter to a public server. `../httpun_eio` is its `eio`
directory, unchanged, vendored only because it must use the same httpun.

Changes from upstream, covered by `test/test_frames.ml`:

- `server_connection.ml`, `reqd.ml`: while the answer to an upgrade request was being
  sent, the connection was still read as HTTP. Websocket frames received at that
  moment ended the read loop, and the connection then stayed open forever with
  nobody reading it.
- `reqd.ml`: failing to send the answer to an upgrade request was ignored, and the
  upgrade took place anyway. It now closes the connection.
