use Test;

# A call whose result is only an operand of an arithmetic or numeric
# comparison operator may leave a parameter returned bare without its
# read-only Scalar (#20099): the operator reads the value either way. Every
# other use of the same call still sees the Scalar (#17094). Every expected
# value was checked against rakudo.

plan 12;

sub s($k) { $k }
sub fib($n) { if $n < 2 { return $n }; return fib($n - 1) + fib($n - 2) }

is fib(20), 6765, 'a recursive sum over parameters returned bare';
is s(1) + s(2), 3, 'operands of +';
is s(5) - s(3), 2, 'operands of -';
is s(2) * s(3), 6, 'operands of *';
ok s(1) < s(2), 'operands of <';
ok s(2) == s(2), 'operands of ==';

is s(1).VAR.^name, 'Scalar', 'a call outside an operator keeps its Scalar';
is fib(1).VAR.^name, 'Scalar', 'so does the recursive routine itself';
my $y := s(4);
is $y.VAR.^name, 'Scalar', 'a bound result keeps its Scalar';
sub r(\x) { x.VAR.^name }
is r(s(1)), 'Scalar', 'an argument to a raw parameter keeps its Scalar';
is (-> $k { $k })(1) + 1, 2, 'a block operand';

# A user infix may take its operand raw, so its operands keep the Scalar.
sub infix:<plus>($a is raw, $b) { $a.VAR.^name }
is s(1) plus 2, 'Scalar', 'a user infix sees the operand Scalar';
