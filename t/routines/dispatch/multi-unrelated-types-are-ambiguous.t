use v6;
use Test;

# Rakudo orders multi candidates by their declared types alone. Two types of
# which neither conforms to the other tie, however near the argument each is,
# and a call that both take is ambiguous (#23098).

plan 24;

sub ambiguous(&call, $what) {
    throws-like &call, X::Multi::Ambiguous, $what;
}

my Int @ints = 1;
my Int %ints = a => 1;

multi a1(Array $a) { 'Array' }
multi a1(Positional[Int] $a) { 'Positional[Int]' }
ambiguous { a1(@ints) }, 'Array and Positional[Int]';
is a1([1]), 'Array', '... only when both take the argument';

multi a2(Int @a) { 'Int @' }
multi a2(Array $a) { 'Array' }
ambiguous { a2(@ints) }, 'Int @a and Array';

multi a3(Int %a) { 'Int %' }
multi a3(Hash $a) { 'Hash' }
ambiguous { a3(%ints) }, 'Int %a and Hash';

multi a4(Iterable $a) { 'Iterable' }
multi a4(@a) { '@' }
ambiguous { a4([1]) }, 'Iterable and @a';

multi a5(Array $a, $b) { 'Array' }
multi a5(Positional[Int] $a, $b) { 'Positional[Int]' }
ambiguous { a5(@ints, 1) }, 'with a second parameter of one type';

multi a6(Str $a) { 'Str' }
multi a6(Int $a) { 'Int' }
ambiguous { a6(<1>) }, 'Str and Int for an allomorph';

role R1 { }
role R2 { }
class Both does R1 does R2 { }
multi b1(R1 $a) { 'R1' }
multi b1(R2 $a) { 'R2' }
ambiguous { b1(Both) }, 'two roles of one class';

class Base { }
class Derived is Base does R1 { }
multi b2(R1 $a) { 'R1' }
multi b2(Base $a) { 'Base' }
ambiguous { b2(Derived) }, 'a role and a parent class';

class K {
    multi method p(Array $a) { 'Array' }
    multi method p(Positional[Int] $a) { 'Positional[Int]' }
}
ambiguous { K.p(@ints) }, 'multi methods';

# What still settles such a pair.
multi c1(R1 $a) { 'R1' }
multi c1(R2 $a) is default { 'R2' }
is c1(Both), 'R2', 'is default';
multi c2(R1 $a, :$x) { 'R1' }
multi c2(R2 $a, :$x) { 'R2' }
is c2(Both), 'R1', 'a named parameter: the first declared that binds';
multi c3(R1 $a) { 'R1' }
multi c3(R2 $a where True) { 'R2' }
is c3(Both), 'R2', 'a where clause';

# Related types are still ordered.
multi d1(Positional $a) { 'Positional' }
multi d1(Array $a) { 'Array' }
is d1(@ints), 'Array', 'Array is a Positional';
multi d2(Int @a) { 'Int @' }
multi d2(@a) { '@' }
is d2(@ints), 'Int @', 'Int @a is an @a';
multi d3(Int @a) { 'Int @' }
multi d3(Array[Int] $a) { 'Array[Int]' }
is d3(@ints), 'Array[Int]', 'Array[Int] is an Int @a';
multi d4(Array[Cool] $a) { 'Array[Cool]' }
multi d4(Array $a) { 'Array' }
is d4(@ints), 'Array', 'Array[Cool] does not take an Array[Int]';
multi d5(Array[Int] $a) { 'Array[Int]' }
multi d5(Array $a) { 'Array' }
is d5(@ints), 'Array[Int]', 'Array[Int] is an Array';

# A role's type object is a Cool, so every role is narrower than Cool.
ok Positional ~~ Cool, 'Positional ~~ Cool';
ok R1 ~~ Cool, 'R1 ~~ Cool';
multi e1(Cool $a) { 'Cool' }
multi e1(Positional $a) { 'Positional' }
is e1([1]), 'Positional', 'Positional over Cool';
multi e2(Cool $a) { 'Cool' }
multi e2(Real $a) { 'Real' }
is e2(1), 'Real', 'Real over Cool';
class CoolR1 is Cool does R1 { }
multi e3(Cool $a) { 'Cool' }
multi e3(R1 $a) { 'R1' }
is e3(CoolR1), 'R1', 'a user role over Cool';
multi e4(Enumeration $a) { 'Enumeration' }
multi e4(Int $a) { 'Int' }
enum E <x y>;
ambiguous { e4(x) }, 'Enumeration and Int';
