use Test;

# A socket's `done` inside `supply { whenever $conn { ... } }` completes that
# supply block, so the subscribing `whenever`'s LAST runs and the `react`
# ends, as for a `Supplier`-backed source (HTTP::Request::Supply's
# `parse-http` over an `IO::Socket::Async` connection).

plan 4;

my $listener = IO::Socket::Async.listen('127.0.0.1', 0);
my $listen-tap = $listener.tap: -> $conn {
    await $conn.write("abc\r\n".encode);
    $conn.close;
};
my $port = await $listen-tap.socket-port;

sub client-supply() {
    my $conn = (await IO::Socket::Async.connect('127.0.0.1', $port)).Supply(:bin);
    supply {
        my $acc = buf8.new;
        whenever $conn -> $chunk {
            $acc ~= $chunk;
            emit $acc.decode;
        }
    }
}

{
    my @got;
    my $last = False;
    my $p = start {
        react { whenever client-supply() -> $v { @got.push: $v; LAST { $last = True } } }
    }
    await Promise.anyof($p, Promise.in(10));
    ok $p.status ~~ Kept, 'the react ends when the socket is done';
    is-deeply @got, ["abc\r\n"], 'the value arrives first';
    ok $last, 'the subscriber LAST phaser runs';
}

{
    my $p = start { react { whenever client-supply() -> $v { } } }
    await Promise.anyof($p, Promise.in(10));
    ok $p.status ~~ Kept, 'it also ends without a LAST phaser';
}

$listen-tap.close;
