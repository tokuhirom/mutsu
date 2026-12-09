# IO::Socket::Async UDP sockets are real OS sockets

`IO::Socket::Async.bind-udp` and `.udp` used to be an in-process simulation. A
bound socket was only an entry in a registry, and `write-to` / `print-to`
delivered straight into that registry. As a result, a datagram never left the
process or arrived from outside it, and `Supply(:bin)` emitted a lossily
decoded `Str` instead of a `Buf[uint8]`.

They are now backed by `std::net::UdpSocket`:

- **Bound sockets.** A bound socket's `.Supply` starts a receiver thread that
  emits one value per datagram: a `Buf[uint8]` under `:bin`, otherwise the
  datagram decoded with the supply's `:enc`. `close` ends the supply and frees
  the port before it returns.
- **Unbound sockets.** An unbound `udp` socket binds an ephemeral sender per
  address family the first time it sends, as libuv does for rakudo.

Net::OSC's `t/basic.t`, an OSC server over UDP, now passes 3/3 as on rakudo
(#20571).
