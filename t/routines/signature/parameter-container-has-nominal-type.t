use v6;
use Test;

# The container of an `is copy` parameter has the nominal type: a subset and
# a `:D` are asked of the argument only.

plan 18;

subset Even of Int where * %% 2;
subset Big of Even where * > 10;

{ my sub f(Even $x is copy) { $x = 3; $x }; is f(2), 3, 'a subset'; dies-ok { f(EVAL '3') }, 'the argument is checked'; }
{ my sub f(Big $x is copy) { $x = 1; $x }; is f(12), 1, 'a subset of a subset'; }
{ my sub f(UInt $x is copy) { $x -= 5; $x }; is f(1), -4, 'UInt'; }
{ my sub f(UInt $x is copy) { $x--; $x }; is f(0), -1, 'a decrement'; }
{ my sub f(UInt $x is copy) { $x = "a" }; throws-like { f(1) }, X::TypeCheck::Assignment, 'the nominal type is checked', message => /'expected Int but got Str'/; }
{ my sub f(UInt $x is copy) { $x.VAR.of }; is f(1), Int, '.VAR.of'; }
{ my sub f(UInt $x is copy) { $x = Nil; $x }; is-deeply f(1), Int, 'Nil resets to it'; }
{ my sub f(Int:D $x is copy) { $x = Int; $x }; is-deeply f(1), Int, 'a definite type'; }
{ my sub f(UInt :$x is copy) { $x = -3; $x }; is f(x => 1), -3, 'a named parameter'; }
{ my sub f(UInt $x is copy = 5) { $x = -3; $x }; is f(), -3, 'a default'; }
{ my &c = -> UInt $x is copy { $x = -1; $x }; is c(1), -1, 'a pointy block'; }
{ my class A { method m(UInt $x is copy) { $x = -1; $x } }; is A.m(1), -1, 'a method'; }
{ my sub f(UInt $x is copy) { { $x = -3 }(); $x }; is f(1), -3, 'from a closure'; }
{ my sub f(UInt $x is copy) { my $y := $x; $y = -3; $x }; is f(1), -3, 'through a binding'; }
{ my sub f(UInt $x is copy) { $x++ for ^3; $x }; is f(1), 4, 'in a loop'; }

{ my UInt $y = 1; throws-like { $y -= 5 }, X::TypeCheck::Assignment, 'a variable keeps its subset'; }
{ my Even $y = 2; my sub f($x is rw) { $x = 3 }; throws-like { f($y) }, X::TypeCheck::Assignment, 'also behind `is rw`'; }
