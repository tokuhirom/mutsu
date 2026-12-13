use Test;

# `IO::Socket::INET` does the `IO::Socket` role, as a type object too, and
# `IO::Socket` is a type a signature may name (HTTP::Server::Simple's
# `role HTTP::Server::Simple[IO::Socket ::SocketType = IO::Socket::INET]`,
# #21781). Checked against rakudo 2026.11.
plan 6;

ok IO::Socket::INET ~~ IO::Socket, 'the INET type object smartmatches IO::Socket';
nok IO::Socket::Async ~~ IO::Socket, 'IO::Socket::Async is no IO::Socket';
nok Int ~~ IO::Socket, 'nor is Int';

role R[IO::Socket ::T = IO::Socket::INET] { method t { T.^name } }
class C does R { }
is C.t, 'IO::Socket::INET', 'a role parameter typed IO::Socket defaults to the INET type';

sub f(IO::Socket $s) { $s.^name }
is f(IO::Socket::INET), 'IO::Socket::INET', 'an IO::Socket parameter binds the INET type object';
is IO::Socket.^name, 'IO::Socket', 'IO::Socket names itself';
