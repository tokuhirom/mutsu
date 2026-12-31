use Test;

# `($a, $b) = LIST` writes the variables, and `self` is the invocant, in
# routines of every place (#25786).

plan 23;

sub swap($q) { my $k = 1; my $l = 2; ($k, $l) = ($l, $k); "$k$l" }
is swap(1), '21', 'a swap in a sub';
sub swap-none() { my $k = 1; my $l = 2; ($k, $l) = ($l, $k); "$k$l" }
is swap-none(), '21', 'in a sub without parameters';
sub flat($q) { my $k = 1; my $l = 2; ($k, $l) = 7, 8; "$k$l" }
is flat(1), '78', 'a list without parentheses';
sub nested() { my $k = 1; my $l = 2; my sub f { ($k, $l) = ($l, $k); $k }; f() ~ $k ~ $l }
is nested(), '221', 'variables of the enclosing sub';
is nested(), '221', 'again';
sub nested-parameter() { my $k = 1; my $l = 2; my sub f($q) { ($k, $l) = (5, $q); $k }; f(6) ~ $k ~ $l }
is nested-parameter(), '556', 'from a nested sub with a parameter';
sub nested-capital() { my $K = 1; my $L = 2; my sub f { ($K, $L) = ($L, $K); $K }; f() ~ $K ~ $L }
is nested-capital(), '221', 'capital names';
sub nested-mixed() { my $k = 1; my sub f($q) { my $z; ($k, $z) = (5, $q); $z }; f(6) ~ $k }
is nested-mixed(), '65', 'one of each';
sub nested-one() { my $k = 1; my sub f { ($k,) = (5, 6); $k }; f() ~ $k }
is nested-one(), '55', 'one variable';
sub nested-array() { my $k = 1; my @a; my sub f { ($k, @a) = (5, 6, 7); $k }; f() ~ @a }
is nested-array(), '56 7', 'an array takes the rest';
sub short($q) { my $k = 1; my $l = 2; ($k, $l) = (5,); $k ~ $l.defined }
is short(1), '5False', 'a list that is too short';
sub typed($q) { my Int $k = 1; my $l = 2; ($k, $l) = ('x', 6); $k }
dies-ok { typed(1) }, 'a type is checked';
my $g = 1; my $h = 2;
sub outer-variables() { ($g, $h) = ($h, $g); "$g$h" }
is outer-variables(), '21', 'variables of the file';
class Swaps {
    has $.x = 1;
    method swap() { my $k = 1; my $l = 2; ($k, $l) = ($l, $k); "$k$l" }
    method inner() { my $k = 1; my $l = 2; my sub f { ($k, $l) = ($l, $k) }; f(); "$k$l" }
    method block() { my $k = 1; my $l = 2; { ($k, $l) = ($l, $k) }(); "$k$l" }
}
is Swaps.new.swap, '21', 'in a method';
is Swaps.new.inner, '21', 'in a sub of a method';
is Swaps.new.block, '21', 'in a block of a method';
is (^3).map({ swap($_) }).join(' '), '21 21 21', 'called repeatedly';

enum Outer <self>;
class WithKey {
    enum Name <self other>;
    method direct() { self.^name }
    method block() { { self }().^name }
    method none() { my sub f { self.^name }; f() }
    method bare() { my sub f { self }; f().^name }
    method parameter() { my sub f($q) { self }; f(1).^name }
}
class Plain { method parameter() { my sub f($q) { self }; f(1).^name } }
is WithKey.new.direct, 'WithKey', 'self is no enum value, in a method';
is WithKey.new.block, 'WithKey', 'nor in a block';
is WithKey.new.none, 'WithKey', 'nor in a nested sub';
is WithKey.new.bare, 'WithKey', 'which answers it';
is WithKey.new.parameter, 'WithKey', 'nor in one with a parameter';
is Plain.new.parameter, 'Plain', 'nor one declared outside the class';
