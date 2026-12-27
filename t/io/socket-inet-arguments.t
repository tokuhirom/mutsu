use Test;

# What `IO::Socket::INET` accepts, what it answers for, and how it refuses.

plan 37;

sub refusal(&code) {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    $message
}

my $server = IO::Socket::INET.new(:listen, :localhost<127.0.0.1>, :localport(0), :5backlog);
is $server.listening, True, 'listening';
is $server.localhost, '127.0.0.1', 'localhost of a listener';
is $server.backlog, 5, 'backlog';
is $server.family, PF_UNSPEC, 'family';
is $server.proto, PROTO_TCP, 'proto';
is $server.type, SOCK_STREAM, 'type';
nok $server.host.defined, 'a listener has no host';
nok $server.port.defined, 'and no port';

my $client = IO::Socket::INET.connect('127.0.0.1', $server.localport);
is $client.host, '127.0.0.1', 'host of a client';
is $client.port, $server.localport, 'port of a client';
nok $client.listening, 'a client does not listen';
nok $client.localport.defined, 'and has no localport of its own';
ok $client.native-descriptor > 2, 'native-descriptor';
is IO::Socket::INET.new(:host<127.0.0.1>, :port($server.localport), :family(PF_INET)).family,
    PF_INET, 'the family given';

is SocketType.enums.elems, 7, 'SocketType';
is SOCK_DGRAM.value, 2, 'SOCK_DGRAM';
is PROTO_UDP.value, 17, 'PROTO_UDP';

my $nothing = 'Nothing given for new socket to connect or bind to. Invalid arguments to .new?';
is refusal({ IO::Socket::INET.new }), $nothing, 'no arguments';
is refusal({ IO::Socket::INET.new(:port(80)) }), $nothing, 'a port without a host';
is refusal({ IO::Socket::INET.new(:host<127.0.0.1>, :port<x>) }), $nothing, 'a port that is no number';
is refusal({ IO::Socket::INET.new(:listen, :localhost<127.0.0.1>, :localport(70000)) }),
    'Invalid port 70000. Must be 0..65535', 'a localport out of range';
is refusal({ IO::Socket::INET.new(:listen) }), 'Invalid port (Int). Must be 0..65535', 'no localport';
like refusal({ IO::Socket::INET.new(:host<127.0.0.1>, :port(99999)) }),
    /'Invalid port 99999. Must be 0..65535'/, 'a port out of range';
throws-like { IO::Socket::INET.new(:host<127.0.0.1>, :port(1), :family(99)) },
    X::Enum::NoValue, 'an unknown family';
is refusal({ IO::Socket::INET.new('127.0.0.1', 80) }),
    "Default constructor for 'IO::Socket::INET' only takes named arguments", 'positional arguments';
is refusal({ IO::Socket::INET.connect('127.0.0.1') }),
    'Too few positionals passed; expected 3 arguments but got 2', 'connect without a port';
is refusal({ IO::Socket::INET.listen('127.0.0.1', 0, 1) }),
    'Too many positionals passed; expected 3 arguments but got 4', 'listen with one too many';

my $peer = $server.accept;
throws-like { $peer.write('x') }, X::TypeCheck::Binding::Parameter, 'write takes a Blob';
is refusal({ $peer.print }), 'Too few positionals passed; expected 2 arguments but got 1', 'print without text';
is refusal({ $peer.put('a', 'b') }), 'Too many positionals passed; expected 2 arguments but got 3', 'put with two';

is $client.close, True, 'close';
is refusal({ $client.close }), 'Not connected!', 'close once more';
for <print put> -> $method {
    is refusal({ $client."$method"('x') }), 'Socket not available', "$method on a closed socket";
}
is refusal({ $client.write(Buf.new(1)) }), 'Socket not available', 'write on a closed socket';
is refusal({ $client.recv }), 'Socket not available', 'recv on a closed socket';
is refusal({ $client.read(1) }), 'Socket not available', 'read on a closed socket';
$server.close;
