use v6;
use Test;

# `return-rw` runs a returned Proxy's FETCH once (rakudo 2026.11) and still
# hands back the Proxy itself. Red's `.^create` relies on that FETCH to
# materialize the new row (its t/028-events waits for that row's SELECT).

plan 8;

my $c = 0;
my $s = 0;
sub mk() { Proxy.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) { $s++ }) }

class D {
    method r() is rw { return-rw Proxy.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) { $s++ }) }
    method m() is rw { Proxy.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) { $s++ }) }
}

D.r;
is $c, 1, 'a sunk return-rw of a Proxy FETCHes it once';

my $x := D.r;
is $c, 2, 'binding the result FETCHes it once';
is $x.VAR.^name, 'Proxy', 'the Proxy itself is what returns';

D.r = 5;
is $c, 3, 'assigning through it FETCHes once';
is $s, 1, 'and STOREs once';

D.m;
is $c, 3, 'an implicit return of a Proxy from a rw method does not FETCH';

my $p := mk();
sub h() is rw { return-rw $p }
h();
is $c, 4, 'return-rw of a bound Proxy FETCHes it once';

sub e() { return-rw mk() }
my $before = $c;
e();
is $c - $before, 1, 'from a plain sub too';
