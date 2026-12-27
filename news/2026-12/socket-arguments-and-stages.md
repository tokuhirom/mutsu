# Sockets check their arguments, and stages over them work

- A stage over the `Supply` of a socket or of `Supply.interval` (`.map`,
  `.grep`, `.lines`, `.reduce`, ...) taps its source once per tap. Several of
  them delivered nothing before.
- `.Promise` of a socket's `Supply` is kept when the connection ends, and
  `.on-close` callbacks run for these sources. `await $supply` no longer
  changes what `$supply` holds.
- `IO::Socket::INET` has `host`, `port`, `localhost`, `localport`, `listening`,
  `family`, `proto`, `type`, `backlog` and `native-descriptor`. The enums
  `SocketType` and `ProtocolType` (`SOCK_STREAM`, `PROTO_TCP`, ...) exist.
- Both socket classes refuse wrong arguments as Rakudo does: a missing host, a
  port out of range, text where `write` needs a `Blob`. A send over a closed
  `IO::Socket::Async` breaks its promise.
- `IO::Socket::Async.listen` accepts any host name that resolves to an address
  of this machine.
