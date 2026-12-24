use v6;
use Test;

# Which candidate a multi picks: a signature that takes an argument apart is
# tried when dispatch reaches it, a pair a conditional yields is positional,
# and a variable of the caller does not stand for a type of the callee.

plan 16;

{
    class C {
        multi method f(@p, UInt:D $c) { 'count' }
        multi method f(@p, ($c, $r)) { 'pair' }
    }
    is C.f([1, 2], 2), 'count', 'a number never reaches the destructuring candidate';
    is C.f([1, 2], (2, 3)), 'pair', 'a list does';
    class P {
        proto method f($p, |) {*}
        multi method f($p where { False }, **@a) { 'slurpy' }
        multi method f($p, ($c, $r)) { 'pair' }
        multi method f($p, Int $c) { 'count' }
    }
    is P.f(1, 2), 'count', 'beside a where clause and a proto';
    is P.f(1, (2, 3)), 'pair', 'beside a where clause and a proto, a list';
}

{
    sub f($x) { $x.raku }
    sub g(*@a, *%h) { @a.elems ~ %h.elems }
    my ($a, $b) = 0, 1;
    my $i = 5;
    is f($a ?? 1 !! :$i), ':i(5)', 'a pair in the last arm of ?? !!';
    is f($b ?? :$i !! 1), ':i(5)', 'in the first arm';
    is f($a || i => 5), ':i(5)', 'after ||';
    my $u;
    is f($u // :$i), ':i(5)', 'after //';
    is g($a ?? 1 !! :$i), '10', 'and a slurpy routine gets it as a positional';
    is g(:$i), '01', 'a written pair is named';
}

{
    class Q {
        subset Kind of Int where 1 | 2;
        multi method e(Kind :$Kind where 1) { "ok $Kind" }
        class Inner { }
        multi method n(Inner :$Inner) { 'ok' }
        method mk { Inner.new }
    }
    for 1 -> $Kind { is Q.e(:$Kind), 'ok 1', 'a caller variable named like a nested subset' }
    for Q.mk -> $Inner { is Q.n(:$Inner), 'ok', 'and like a nested class' }
}

{
    class H is Hash { }
    class A is Array { }
    multi m(Associative $x) { 'assoc' }
    multi m(Positional $x) { 'pos' }
    multi m($x) { 'any' }
    is m(H.new), 'assoc', 'a subclass of Hash is Associative';
    is m(A.new), 'pos', 'a subclass of Array is Positional';
}

{
    class R {
        method m(&f (Int --> Int)) { 'body' }
        our method v(Int $x --> Int) { 1 }
    }
    my $h = R.^lookup('m').wrap(-> $self, |c { 'wrapped' });
    is R.m(&R::v), 'wrapped', 'a wrapped method hands its arguments over unbound';
    $h.restore;
    dies-ok { R.m(&R::v) }, 'without the wrapper the signature takes the routine apart';
}
