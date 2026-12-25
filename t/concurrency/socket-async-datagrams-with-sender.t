use Test;

# `Supply(:datagram)` of a UDP socket, what `close`, a refused `bind-udp` and a
# refused datagram answer, and the exception a `listen` quits with (#23533).

plan 22;

# The port is one the system gave a socket that is closed again.
sub bound() {
    for ^20 {
        my $probe = IO::Socket::INET.new(:listen, :localhost<127.0.0.1>, :localport(0));
        my $port = $probe.localport;
        $probe.close;
        my $socket = try IO::Socket::Async.bind-udp('127.0.0.1', $port);
        return $socket, $port if $socket.defined;
    }
    die 'no port to bind';
}

# The first thing `$supply` emits; a datagram that got lost is sent again.
sub first-of($supply, &send) {
    my $got = Promise.new;
    $supply.tap({ $got.keep($_) if !$got });
    for ^10 {
        await send;
        await Promise.anyof($got, Promise.in(2));
        last if $got;
    }
    await $got
}

my ($in, $port) = bound;
my ($out, $from) = bound;

my $text = first-of($in.Supply(:datagram), { $out.print-to('127.0.0.1', $port, 'hé') });
is $text.^name, 'IO::Socket::Async::Datagram', 'a supply of datagrams emits datagrams';
is $text.data, 'hé', 'the data is text';
is $text.hostname, '127.0.0.1', 'it knows the host it came from';
is $text.port, $from, '... and the port';
is $text.raku, "IO::Socket::Async::Datagram.new(data => \"hé\", hostname => \"127.0.0.1\", port => $from)", '.raku';
my $encoded = $text.encode;
is-deeply $encoded.data.list, (104, 195, 169), 'encode encodes the data';
is $encoded.port, $from, '... and keeps the address';
is $text.data, 'hé', '... and the datagram it was called on';
is-deeply $text.encode('latin-1').data.list, (104, 233), 'encode takes an encoding';
throws-like { $text.decode }, X::AdHoc, message => 'Cannot decode a datagram with Str data', 'text is not decoded';
$in.close;

($in, $port) = bound;
my $bytes = first-of($in.Supply(:datagram, :bin), { $out.print-to('127.0.0.1', $port, 'hé') });
is-deeply $bytes.data.list, (104, 195, 169), 'the data is bytes under :bin';
is $bytes.decode.data, 'hé', 'decode decodes the data';
is $bytes.decode('latin-1').data, 'hÃ©', 'decode takes an encoding';
throws-like { $bytes.encode }, X::AdHoc, message => 'Cannot encode a datagram with Blob data', 'bytes are not encoded';

throws-like { IO::Socket::Async.bind-udp('127.0.0.1', $port) }, X::AdHoc, 'a bound port is refused';
try IO::Socket::Async.bind-udp('127.0.0.1', $port);
like $!.^name, /'X::Await::Died'/, '... as an await';

my $large = $out.write-to('127.0.0.1', $port, Buf.new(0 xx 70_000));
isa-ok $large, Promise, 'sending a datagram that is too long answers a promise';
throws-like { await $large }, X::AdHoc, message => /'message too long'/, '... that is broken';

is-deeply $in.close, True, 'close of a UDP socket is True';

my $tap = IO::Socket::Async.listen('127.0.0.1', 0).tap(-> $ { });
my $held = await $tap.socket-port;
my $client = await IO::Socket::Async.connect('127.0.0.1', $held);
is-deeply $client.close, True, 'close of a connection is True';
is-deeply $client.close, True, '... also the second time';
my $quit = Promise.new;
IO::Socket::Async.listen('127.0.0.1', $held).tap(-> $ { }, quit => { $quit.keep($_) });
await Promise.anyof($quit, Promise.in(20));
isa-ok $quit.result, X::AdHoc, 'listening on a held port quits with an X::AdHoc';

$out.close;
# Rakudo stops with a panic when a listener is closed after another failed.
exit;
