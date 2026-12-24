use Test;

# The promise of a write on an IO::Socket::Async is kept with the number of
# bytes sent (#23533).

plan 7;

my $listen = IO::Socket::Async.listen('127.0.0.1', 0);
my $received = Promise.new;
my $tap = $listen.tap(-> $c {
    my $all = Buf.new;
    $c.Supply(:bin).tap({ $all.append($_) }, done => { $received.keep($all) });
});
my $c = await IO::Socket::Async.connect('127.0.0.1', await($tap.socket-port), :enc<latin-1>);
is-deeply await($c.write(Buf.new(1, 2, 3))), 3, '`write` gives the number of bytes';
is-deeply await($c.write(Buf.new)), 0, 'none is 0';
is-deeply await($c.print('Öl')), 2, '`print` counts the bytes of the encoding';
$c.close;
is-deeply (await $received).list.List, (1, 2, 3, 0xD6, 0x6C), 'and they all arrive';
$tap.close;

my $udp = IO::Socket::Async.udp;
my $in;
my $port = (40000 .. 60000).pick(20).first: { try { $in = IO::Socket::Async.bind-udp('127.0.0.1', $_) }; $in.defined };
my $datagrams = Channel.new;
$in.Supply.tap({ $datagrams.send($_) });
is-deeply await($udp.print-to('127.0.0.1', $port, 'hé')), 3, '`print-to` too';
is $datagrams.receive, 'hé', 'the datagram arrives';
is-deeply await($udp.write-to('127.0.0.1', $port, Buf.new(65, 66))), 2, 'and `write-to`';
