# UDP datagrams come with their sender

`Supply(:datagram)` of an `IO::Socket::Async` UDP socket emitted the bare text
or bytes. It now emits `IO::Socket::Async::Datagram` objects, so a server can
answer whoever sent one:

```raku
my $socket = IO::Socket::Async.bind-udp('127.0.0.1', 5000);
$socket.Supply(:datagram).tap: -> $d {
    $socket.print-to($d.hostname, $d.port, "got { $d.data }");
}
```

`.encode` and `.decode` give a copy of the datagram with its data converted.

Three answers of the asynchronous sockets follow Rakudo too: `.close` is
`True`, a datagram the system refuses breaks the promise of `write-to` instead
of throwing at the call, and a `listen` that fails quits with an `X::AdHoc`.
