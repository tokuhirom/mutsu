use Test;

# Parameter, return and variable type checks against package-qualified
# classes and roles, repeated so the instance type-check memo answers them.
# The memo's registry half is remembered per type spelling; the answer must
# still follow the class hierarchy, smileys, subsets and enums.

plan 13;

module Pkg {
    role R is export { }
    class Base is export { }
    class Leaf is Base does R is export { }
    class Other is export { }
}

sub takes-base(Pkg::Base $x --> Pkg::Base) { $x }
sub takes-role(Pkg::R:D $x) { 'role' }
sub ret-leaf($x --> Pkg::Leaf) { $x }

my $leaf = Pkg::Leaf.new;
my $ok = 0;
$ok++ if takes-base($leaf) === $leaf for ^50;
is $ok, 50, 'a subclass instance passes a qualified parameter and return type';

throws-like { takes-base(Pkg::Other.new) }, X::TypeCheck::Binding,
    'an unrelated class still fails after the memo answered';
is takes-role($leaf), 'role', 'a qualified role with :D accepts a composer';
throws-like { takes-role(Pkg::Leaf) }, X::Parameter::InvalidConcreteness,
    'the :D smiley still rejects a type object';
throws-like { ret-leaf(Pkg::Base.new) }, X::TypeCheck::Return,
    'a parent instance fails a qualified return type';

my Pkg::Base $var = $leaf;
ok $var === $leaf, 'a qualified variable type accepts a subclass instance';
throws-like { $var = Pkg::Other.new }, X::TypeCheck::Assignment,
    'a qualified variable type rejects an unrelated instance';

subset Small of Int where * < 10;
sub small(Small $n) { $n }
is small(3), 3, 'a subset parameter accepts a matching value';
throws-like { small(30) }, X::TypeCheck::Binding,
    'a subset parameter still reads the value';

enum Colour <red green>;
sub colour(Colour $c) { $c }
is colour(green), green, 'an enum parameter accepts its value';
throws-like { colour(1) }, X::TypeCheck::Binding, 'an enum parameter rejects an Int';

# A lexical class shadowing a package class of the same short name.
class Thing { method who { 'outer' } }
sub outer-thing(Thing $t) { $t.who }
{
    my class Thing { method who { 'inner' } }
    sub inner-thing(Thing $t) { $t.who }
    is inner-thing(Thing.new), 'inner', 'the lexical class is the type in its scope';
}
is outer-thing(Thing.new), 'outer', 'the outer class is the type outside it';
