use v6;
use Test;

# A closure of a class body and the methods share a variable that a method
# rebinds; `our $x` of a module is rebound from a block of its routine.

plan 17;

{
    my class K {
        my $x = 1;
        my $rd = -> { $x };
        method rb($v) { my $t = $v; $x := $t; 1 }
        method w { $x = 50 }
        method seen { ($x, $rd()) }
    }
    is-deeply K.seen, (1, 1), 'before any rebind';
    for 6, 7, 8 -> $v {
        K.rb($v);
        is-deeply K.seen, ($v, $v), "the closure reads the variable bound to $v";
        K.w;
        is-deeply K.seen, (50, 50), 'and what is assigned to it';
    }
}

{
    my class K {
        my @a = 1;
        my $rd = -> { @a };
        method rb($v) { my @t = $v; @a := @t; 1 }
        method seen { ~@a, ~$rd() }
    }
    K.rb(5);
    K.rb(6);
    is-deeply K.seen, ('6', '6'), 'an array rebound twice';
}

{
    my class K {
        my $x = 1;
        my $first := $x;
        my $rd = -> { $x };
        method rb($v) { $x := $v; 1 }
        method seen { ($x, $first, $rd()) }
    }
    K.rb(5);
    K.rb(6);
    is-deeply K.seen, (6, 1, 6), 'a name bound to the first container keeps it';
}

module M {
    our $x = 1;
    our @a = 1;
    our sub in-block { { $x := my $ = 4 }; $x }
    our sub named($v) { my $t = $v; $x := $t; $x }
    our sub twin { my $t = 7; $x := $t; $x++; $t }
    our sub list { { my @t = 4, 5; @a := @t }; @a }
    our sub get { $x }
    module N {
        our sub inner { my $t = 9; $x := $t; $x }
    }
}
is M::in-block(), 4, 'our $x bound from a nested block';
is (M::named(5), M::get()), (5, 5), 'our $x bound to a named variable';
is (M::named(6), M::get()), (6, 6), 'and again';
is M::twin(), 8, 'both names mean one container';
is ~M::list(), '4 5', 'our @a bound from a nested block';
is (M::N::inner(), M::get()), (9, 9), 'our $x bound from a package inside';

module O {
    our $x = 1;
    { my $x = 3; our sub block-own { $x := my $ = 4; $x } }
    our sub get { $x }
}
is (O::block-own(), O::get()), (4, 1), 'the variable of a block is another';

{
    my class K {
        my $x = 1;
        my $y = 2;
        my $rd = -> { $x, $y };
        method swap { my $t := $x; $x := $y; $y := $t; 1 }
        method seen { ($x, $y, |$rd()) }
    }
    K.swap;
    K.swap;
    K.swap;
    is-deeply K.seen, (2, 1, 2, 1), 'two variables exchanged by binding';
}
