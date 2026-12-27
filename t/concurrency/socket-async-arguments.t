use Test;

# What `IO::Socket::Async`'s methods accept, and a send over a closed socket.

plan 21;

sub refusal(&code) {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    $message
}

like refusal({ IO::Socket::Async.new }), /'Cannot create an asynchronous socket directly'/, 'new';
is refusal({ IO::Socket::Async.connect('127.0.0.1') }),
    'Too few positionals passed; expected 3 arguments but got 2', 'connect without a port';
is refusal({ IO::Socket::Async.listen('127.0.0.1') }),
    'Too few positionals passed; expected 3 or 4 arguments but got 2', 'listen without a port';
is refusal({ IO::Socket::Async.udp(1) }),
    'Too many positionals passed; expected 1 argument but got 2', 'udp takes nothing';
for <connect listen bind-udp> -> $method {
    for 99999, -1 -> $port {
        throws-like { IO::Socket::Async."$method"('127.0.0.1', $port) },
            X::TypeCheck::Binding::Parameter, "$method on port $port";
    }
}

my $listener = IO::Socket::Async.listen('127.0.0.1', 0).tap(-> $c { });
my $conn = await IO::Socket::Async.connect('127.0.0.1', await $listener.socket-port);
is $conn.enc, 'utf8', 'enc';
throws-like { $conn.write('x') }, X::TypeCheck::Binding::Parameter, 'write takes a Blob';
is refusal({ $conn.print }), 'Too few positionals passed; expected 2 arguments but got 1', 'print without text';
is (await $conn.print('é')), 2, 'print answers the bytes sent';
$conn.close;
for $conn.print('x'), $conn.write(Blob.new(1)) -> $sent {
    try await $sent;
    is $sent.status, Broken, 'a send over a closed connection is broken';
    is $sent.cause.message, 'Cannot write to a closed socket', 'with why';
}
$listener.close;

my $udp = IO::Socket::Async.udp;
throws-like { $udp.print-to('127.0.0.1', 99999, 'x') }, X::TypeCheck::Binding::Parameter, 'print-to a wrong port';
is refusal({ $udp.print-to('127.0.0.1', 1) }),
    'Too few positionals passed; expected 4 arguments but got 3', 'print-to without text';
throws-like { $udp.write-to('127.0.0.1', 1, 'x') }, X::TypeCheck::Binding::Parameter, 'write-to takes a Blob';
$udp.close;
