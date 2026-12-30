use Test;

# `<8000>` is an IntStr, and so an Int that names a port.

plan 4;

my $server = IO::Socket::INET.new(:localhost<127.0.0.1>, :localport<0>, :listen);
my $port = $server.localport;
ok $port > 0, ':localport<0> takes any free port';

my $client = IO::Socket::INET.new(:host<127.0.0.1>, :port(IntStr.new($port, ~$port)));
$client.print("hello\n");
my $peer = $server.accept;
is $peer.get, 'hello', 'an IntStr as :port';
.close for $client, $peer, $server;

throws-like { IO::Socket::INET.new(:localhost<127.0.0.1>, :localport<70000>, :listen) }, Exception,
    :message(/'Invalid port 70000. Must be 0..65535'/), 'one out of range is named';
dies-ok { IO::Socket::INET.new(:localhost<127.0.0.1>, :localport("0"), :listen) }, 'a Str is no port';
