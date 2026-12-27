use v6;
use Test;

# `self` in the signature of a method that belongs to no class is the invocant
# it is called on.

plan 11;

{
    my $m = method ($x = self) { $x };
    is 3.$m, 3, 'a default of a method literal';
    is $m(4), 4, 'called with the invocant as an argument';
    is 3.$m(5), 5, 'an argument is taken before the default';
}
{
    my method f($x = self) { $x }
    is 3.&f, 3, 'a default of a lexical method';
}
{
    my $m = method (:$x = self) { $x };
    is 3.$m, 3, 'a named parameter';
    my $n = method ($x = $.abs) { $x };
    is (-3).$n, 3, 'a call on self';
    my $o = method ($s: $x = self) { $x + $s };
    is 3.$o, 6, 'beside a named invocant';
}
{
    my $m = method ($x where { self == 3 }) { $x };
    is 3.$m(7), 7, 'a where clause that holds';
    dies-ok { 4.$m(7) }, 'and one that does not';
}
{
    class A {
        method h {
            my $m = method ($x = self) { $x };
            (5.$m, self)
        }
    }
    my ($inner, $outer) = A.new.h;
    is $inner, 5, 'in a method of a class, not the outer invocant';
    isa-ok $outer, A, 'which is still self afterwards';
}
