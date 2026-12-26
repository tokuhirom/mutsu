use v6;
use Test;

# `.HOW.archetypes` answers every flag the metaobject of a kind of type has.

plan 24;

my @flags = <nominal nominalizable inheritable inheritalizable composable
    composalizable parametric coercive definite augmentable>;
sub flags(Mu \type) { @flags.grep({ type.HOW.archetypes(type)."$_"() }).join(' ') }

class A { }
role R { }
role P[::T] { }
enum E <a b>;
subset Small of Int where * < 10;
module M { }
package Pk { }
grammar G { }

my $class = 'nominal inheritable augmentable';
my $role  = 'nominal inheritalizable composable parametric';
my $enum  = 'nominal composalizable augmentable';

is flags(A), $class, 'a class';
is flags(A.new), $class, 'an object of a class';
is flags(A but R), $class, 'an object with a role mixed in';
is flags(G), $class, 'a grammar';
is flags(Int), $class, 'a core class';
is flags(Mu), $class, 'Mu';
is flags(Array[Int]), $class, 'a parameterized class';
is flags(R), $role, 'a role';
is flags(P[Int]), $role, 'a role with an argument';
is flags(Positional), $role, 'a core role';
is flags(buf8), $role, 'buf8';
is flags(E), $enum, 'an enum';
is flags(a), $enum, 'a value of an enum';
is flags(Bool), $enum, 'Bool';
is flags(Small), 'nominalizable', 'a subset';
is flags(UInt), 'nominalizable', 'a core subset';
is flags(int), 'nominal', 'a native type';
is flags(M), '', 'a module';
is flags(Pk), '', 'a package';
is flags(Int:D), 'nominalizable definite', 'a definite type';
is flags(Int(Str)), 'nominalizable coercive', 'a coercion type';

ok A.^is_composed === 1 && Int.^is_composed === 1, '.^is_composed of a class is 1';
dies-ok { R.^is_composed }, 'the metaobject of a role has no is_composed';
dies-ok { Small.^is_composed }, 'nor has that of a subset';
