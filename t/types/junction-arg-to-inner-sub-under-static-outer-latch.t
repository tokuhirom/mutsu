use v6;
use Test;

# A `sub` declared in a block is called through its activation's code object
# once the program may read another frame's lexical chain (the static-outer
# latch, ADR-12529 A1 (b)): a `CALLER::OUTER::` read anywhere sets it, and so
# does a module that uses Test. That call still autothreads a Junction
# argument over an `Any` parameter (#20303). Every expectation is what rakudo
# prints.

plan 5;

sub peek { CALLER::OUTER::<$nothing> }

{
    sub f($a) { $a * 2 }
    my $x = f(1|2);
    is $x.raku, 'any(2, 4)', 'a block sub autothreads a Junction';
}

{
    sub g($a, $b) { $a + $b }
    my $y = g(1|2, 10);
    ok $y == 11 | 12, 'with a second argument too';
}

{
    sub h(Mu $a) { $a.^name }
    my $z = h(1|2);
    is $z, 'Junction', 'a Mu parameter takes the Junction itself';
}

{
    my $count = 0;
    sub n($a, :$b) { $count++; $a ~ $b }
    my Mu $r = n(1, b => 2|3);
    is $count, 2, 'a Junction in a named argument autothreads too';
}

{
    sub k($a) { $a + 1 }
    my $plain = k(41);
    is $plain, 42, 'a plain call is unchanged';
}
