use Test;

# `cas` on an attribute reads and swaps the instance's own attribute cell.
# The compiler used to store the method's local copy of the attribute back
# by name before every `cas` (a by-name write costing more than the swap
# itself, #12120); these pin what the swap sees without that store: a value
# assigned just before the `cas`, the block form, a `cas` from a closure made
# in the method, and non-Int values. An Int stored into an `atomicint` skips
# the general type check, so a wrong type must still be refused.

plan 9;

my class A {
    has atomicint $.v = 0;
    has $.o = 1;
    method assigned-then-cas() { $!v = 5; my $r = cas($!v, 5, 7); "$r $!v" }
    method block-form() { $!o = 3; cas $!o, -> $x { $x * 10 }; $!o }
    method from-closure() { my $c = { cas $!o, -> $x { $x + 1 } }; $c(); $c(); $!o }
    method str-values() { $!o = 'a'; my $r = cas($!o, 'a', 'b'); "$r $!o" }
    method failed-compare() { $!v = 1; my $r = cas($!v, 2, 9); "$r $!v" }
}

my $a = A.new;
is $a.assigned-then-cas, '5 7', 'a cas sees the attribute value assigned just before it';
is $a.block-form, 30, 'the block form swaps the attribute';
is $a.from-closure, 32, 'a cas in a closure made in the method swaps the attribute';
is $a.str-values, 'a b', 'a Str-valued attribute swaps';
is $a.failed-compare, '1 1', 'a failed compare leaves the attribute alone';
is $a.o, 'b', 'the accessor sees the last swap';

my atomicint $n = 3;
is cas($n, 3, 4), 3, 'an Int into an atomicint lexical swaps';
is $n, 4, 'and the lexical holds the new value';
throws-like { my Int $t = 1; cas $t, 1, 'x' }, X::TypeCheck,
    'a cas storing a Str into an Int variable is still refused';
