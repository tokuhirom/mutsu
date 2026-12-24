use Test;

# How an IO::Socket::INET sends and receives text: the line ends `nl-in` and
# `nl-out`, the encoding, and `recv` by characters (#23533).

plan 27;

sub pair(*%options) {
    my $listener = IO::Socket::INET.new(:localhost<127.0.0.1>, :localport(0), :listen);
    my $client = IO::Socket::INET.new(:host<127.0.0.1>, :port($listener.localport), |%options);
    my $accepted = $listener.accept;
    $listener.close;
    ($client, $accepted)
}

{
    my ($c, $a) = pair;
    is-deeply $c.nl-in.List, ("\n", "\r\n"), '`nl-in` is \n and \r\n at first';
    is $c.nl-out, "\n", '`nl-out` is \n at first';
    is $c.encoding, 'utf8', 'the encoding is utf8 at first';
    $c.nl-out = "\r\n";
    is $c.nl-out, "\r\n", '`nl-out` can be set';
    ok $c.put('one'), '`put` answers True';
    $c.put('two');
    is $a.recv(10), "one\r\ntwo\r\n", '`put` adds what `nl-out` says';
    $c.nl-in = '!';
    is $c.nl-in, '!', '`nl-in` can be set';
    $a.print('ab!c!d');
    $a.close;
    is $c.get, 'ab', 'a line ends where `nl-in` says';
    $c.nl-in = <! d>;
    is $c.get, 'c', 'also when it is a list';
    is $c.get, '', 'whose every element ends a line';
    nok $c.get.defined, 'and nothing is left';
    $c.close;
}

{
    my ($c, $a) = pair :nl-out("--"), :nl-in("\r\n"), :encoding<latin-1>;
    is $c.nl-out, '--', '`new` takes `nl-out`';
    is $c.nl-in, "\r\n", '`new` takes `nl-in`';
    is $c.encoding, 'latin-1', '`new` takes an encoding';
    $c.put('é');
    is-deeply $a.read(3).list, (0xE9, 0x2D, 0x2D), 'text is sent in the encoding';
    $a.write(Blob.new(0xD6, 0x6C, 0x0A, 0x0D, 0x0A, 0xE9));
    $a.close;
    is $c.get, "Öl\n", 'a line is received in it';
    is $c.recv, 'é', 'and so is the rest';
    $c.close;
}

{
    my ($c, $a) = pair;
    my $combined = "x\x[323]";
    $a.print("a{$combined}é♥b\x[0301]c");
    $a.close;
    is $c.recv(2), "a$combined", '`recv(n)` counts characters, not codepoints';
    is $c.recv(1), 'é', 'and leaves the others for the next call';
    is $c.recv(2), "♥b\x[0301]", 'however they are written';
    is $c.recv(9), 'c', 'the last call gets what is left';
    is $c.recv(9), '', 'and the one after it nothing';
    $c.close;
}

{
    my ($c, $a) = pair;
    $a.print("line\nabcdef");
    $a.close;
    is $c.get, 'line', '`get` reads one line';
    is $c.recv(2), 'ab', '`recv` goes on after it';
    is-deeply $c.read(4).decode, 'cdef', 'and `read` after that';
    is $c.read(4).elems, 0, 'nothing is left';
    is-deeply $c.recv(:bin).elems, 0, 'in any form';
    $c.close;
}
