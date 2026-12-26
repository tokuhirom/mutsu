use Test;

# A block called through a variable runs on the caller's names. None of its own
# may stay visible there after the call, whatever its last statement hands out.

plan 14;

sub seen(&call) { (try { call() }) // 'undeclared' }

{ my &c = -> $x is raw { $x }; c(3) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an `is raw` parameter as the value'; }
{ my &c = -> $x is copy { $x++; $x }; c(3) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an `is copy` parameter as the value'; }
{ my &c = -> $x = 3 { $x }; c() for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an omitted parameter as the value'; }
{ my &c = -> ($x, $y) { $x }; c((3, 4)) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'a part of a destructured parameter'; }
{ my &c = -> ($x is copy, $y) { $x }; c((3, 4)) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an `is copy` part'; }
{ my &c = -> ($x is raw, $y) { $x }; c((3, 4)) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an `is raw` part'; }
{ my &c = -> $x { my $y = $x; $y }; c(3) for ^3;
  is seen({ EVAL '$y' }), 'undeclared', 'a variable of the block'; }
{ my &c = sub ($x is raw) { $x }; c(3) for ^3;
  is seen({ EVAL '$x' }), 'undeclared', 'an anonymous sub'; }

# The caller's own variable of the same name keeps its value.
sub same-name-raw() { my &c = -> $x is raw { $x }; my $x = 'mine'; c(3); (EVAL '$x'), $x }
is-deeply same-name-raw(), ('mine', 'mine'), 'the caller keeps its `$x`' for ^2;
sub same-name-part() { my &c = -> ($x, $y) { $x }; my $x = 'mine'; c((3, 4)); (EVAL '$x'), $x }
is-deeply same-name-part(), ('mine', 'mine'), 'also with a destructured parameter' for ^2;

# A part without a trait is read-only, also when it is the value of the call.
{ my &c = -> ($x, $y) { $x };
  my $r := c((3, 4));
  dies-ok { $r = 5 }, 'the value of a part cannot be assigned to'; }
{ sub f(($x, $y)) is rw { $x }
  dies-ok { f((3, 4)) = 5 }, 'nor through an `is rw` sub'; }
