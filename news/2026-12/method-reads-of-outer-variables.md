# Methods that read a variable around their class are several times faster

A method that reads a `my` variable of the file, of an enclosing routine or of
its class body (`my $k = 5; class A { method f($x) { $k + $x } }`) is now
compiled like one that reads attributes only. Such a call used to go back to
an ordinary method frame every time.
