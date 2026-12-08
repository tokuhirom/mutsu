use Test;

# IO::Socket::Async UDP sockets are real OS sockets: a bound socket's Supply
# emits each received datagram, a Buf[uint8] under :bin, and datagrams cross
# process boundaries (#20571).

plan 9;

sub received(Supply $s, *%opts) {
    my $p = Promise.new;
    $s.tap: -> $v { $p.keep($v) unless $p };
    $p
}

sub within(Promise $p) {
    await Promise.anyof($p, Promise.in(10));
    $p.status ~~ Kept ?? $p.result !! Nil
}

{
    my $rx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $port = $rx.socket-port;
    ok $port > 0, 'binding port 0 reports the port the OS picked';
    my $got = received($rx.Supply(:bin));
    await IO::Socket::Async.udp.write-to('127.0.0.1', $port, Blob.new(1, 2, 3));
    my $buf = within($got);
    isa-ok $buf, Buf, 'a :bin Supply emits a Buf';
    is-deeply $buf.list, (1, 2, 3), 'the Buf holds the datagram bytes';
    $rx.close;
}

{
    my $rx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $got = received($rx.Supply);
    await IO::Socket::Async.udp.print-to('127.0.0.1', $rx.socket-port, "h\x[E9]llo");
    is within($got), "h\x[E9]llo", 'a text Supply decodes each datagram';
    $rx.close;
}

{
    my $rx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $port = $rx.socket-port;
    dies-ok { IO::Socket::Async.bind-udp('127.0.0.1', $port) },
        'binding a port in use dies';
    $rx.close;
    lives-ok { IO::Socket::Async.bind-udp('127.0.0.1', $port).close },
        'close frees the port';
}

{
    my $rx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $port = $rx.socket-port;
    my $got = received($rx.Supply);
    my $proc = run $*EXECUTABLE, '-e',
        "await IO::Socket::Async.udp.print-to('127.0.0.1', $port, 'from another process')";
    ok $proc, 'the sending process ran';
    is within($got), 'from another process', 'a datagram from another process arrives';
    $rx.close;
}

{
    my $rx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $port = $rx.socket-port;
    my $tx = IO::Socket::Async.bind-udp('127.0.0.1', 0);
    my $got = received($rx.Supply);
    await $tx.print-to('127.0.0.1', $port, 'from a bound socket');
    is within($got), 'from a bound socket', 'a bound socket sends too';
    $rx.close;
    $tx.close;
}
