use Test;

# `self` in code nested in a method, and `f()` calls of a nested sub (#23855).

plan 13;

class P {
    has $.n = 7;
    method block() { my &b = { self.n }; b() }
    method nested() { my sub inner() { self.n }; inner() ~ inner() }
    method loop-calls() { my sub inner() { self }; my @r; for ^3 { @r.push: inner().n }; @r.join(',') }
    method map-self() { (1..3).map({ self.n + $_ }).join(',') }
    method hidden-by-constant() { { self.n }() }
    method other(P $o) { my sub inner() { self.n }; inner() ~ $o.nested ~ inner() }
    method recurse($d) { my sub inner() { self.n + $d }; $d ?? self.recurse($d - 1) ~ inner() !! inner() }
    method type-object() { my sub inner() { self }; inner() }
    method dies() { my sub inner() { die 'oops' }; inner() }
}
is P.new.block, 7, 'in a block';
is P.new.nested, '77', 'in a nested sub';
is P.new.loop-calls, '7,7,7', 'in a nested sub called in a loop';
is P.new.map-self, '8,9,10', 'in a block of .map';
{
    my constant self = 3;
    is P.new.hidden-by-constant, 7, 'not a constant of the name';
}
is P.new(n => 1).other(P.new(n => 2)), '1221', 'each activation has its own';
is P.new.recurse(3), '78910', 'recursion too';
is P.type-object.^name, 'P', 'a type object';
is (try P.new.dies) // $!.message, 'oops', 'an exception from f()';

sub outer() { my $c = 0; my sub f() { ++$c }; f(); f; f(); $c }
is outer(), 3, 'f() and f';
sub args() { my sub f($x = 5) { $x }; f() ~ f(1) ~ f() }
is args(), '515', 'a default';
sub slurpy() { my sub f(*@a, *%h) { @a.elems ~ %h.elems }; f() ~ f(1) ~ f(:a) }
is slurpy(), '001001', 'no argument reaches a slurpy';
sub capture() { my sub f(|c) { c.elems ~ c.hash.elems }; f() }
is capture(), '00', 'nor a capture';
