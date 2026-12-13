# `IO::Socket::INET` is an `IO::Socket` as a type object too

`IO::Socket::INET ~~ IO::Socket` was False, and a parameter typed
`IO::Socket` refused the INET type object, so HTTP::Server::Simple's
`role HTTP::Server::Simple[IO::Socket ::SocketType = IO::Socket::INET]`
failed its default's type check (#21781). `sub f(IO::Socket $s)` also no
longer fails to parse with "Invalid typename".
