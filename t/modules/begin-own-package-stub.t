use v6;
use Test;

# A package's stub type object exists while its body is parsed (rakudo's
# `$*PACKAGE`), so a computed constant or BEGIN in the body that names the
# package runs at parse time (ADR-20414, #20595). It then no longer holds a
# later computed constant back: `M` below sees `@a` still empty.

plan 6;

class P { constant K = P.^name ~ '!'; method k { K } }
is P.k, 'P!', 'a class-body constant names its own class';

my @a = 1, 2;
sub i { constant M = @a.elems; M }
is i(), 0, 'a later constant is still computed at parse time';

class A { class B { constant N = B.^name ~ '/' ~ A.^name; method n { N } } }
is A::B.n, 'A::B/A', 'a nested class names itself and its outer class';

module Mo { constant T = Mo.^name; our sub t { T } }
is Mo::t(), 'Mo', 'a module body';

class D::E { constant F = D::E.^name; method f { F } }
is D::E.f, 'D::E', 'a qualified class name';

my $seen;
class Q { BEGIN { $seen = Q.^name } }
is $seen, 'Q', 'a BEGIN in the body';
