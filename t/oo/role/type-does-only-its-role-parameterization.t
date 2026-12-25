use Test;

# A type does the parameterizations of a role it was composed with, and no
# other, whether it is asked as a type object, an instance or a mixin (#23766).

plan 50;

role One[::T] { }
class OneInt does One[Int] { }
nok OneInt ~~ One[Str], 'a type object does no other parameterization';
ok OneInt ~~ One[Int], 'it does its own';
ok OneInt ~~ One[Cool], 'and a wider one';
ok OneInt ~~ One, 'and the bare role';
nok OneInt.new ~~ One[Str], 'an instance neither';
nok OneInt.does(One[Str]), '.does agrees';
nok OneInt.^does(One[Str]), '.^does agrees';
ok OneInt.does(One[Int]), '.does of its own';

class Sub is OneInt { }
ok Sub ~~ One[Int], 'a subclass does it';
nok Sub ~~ One[Str], 'and no other';
subset Narrow of OneInt;
ok Narrow ~~ One[Int], 'so does a subset';
nok Narrow ~~ One[Str], 'and no other';

role Value[$v] { }
class Three does Value[3] { }
ok Three ~~ Value[3], 'a value argument';
nok Three ~~ Value[4], 'another value';
class Word does Value['x'] { }
ok Word ~~ Value['x'], 'a string argument';
nok Word ~~ Value['y'], 'another string';

class Two does One[Int] does One[Str] { }
is (One[Int], One[Str], One[Rat]).map({ Two ~~ $_ }).join(' '), 'True True False',
    'a role composed twice';

multi pick(One[Str]) { 'str' }
multi pick(One[Int]) { 'int' }
is pick(OneInt), 'int', 'dispatch on a type object';
is pick(OneInt.new), 'int', 'dispatch on an instance';

# Through a role that does another one
role Fwd[::X] does One[X] { }
role Fwd2[::T] does Fwd[T] { }
class ViaTwo does Fwd2[Int] { }
ok ViaTwo ~~ One[Int], 'through two roles';
ok ViaTwo.new ~~ One[Int], 'an instance through two roles';
nok ViaTwo ~~ One[Str], 'not another through two roles';
ok Fwd2[Int] ~~ One[Int], 'a curried role itself';
nok Fwd2[Int] ~~ One[Str], 'a curried role does no other';

role Nested[::X] does One[Array[X]] { }
class HasNested does Nested[Int] { }
ok HasNested ~~ One[Array[Int]], 'a parameter inside an argument';
nok HasNested ~~ One[Array[Str]], 'and no other';

role Fixed does One[Int] { }
my $mixed = 5 but Fixed;
ok $mixed ~~ One[Int], 'a value with the role mixed in';
nok $mixed ~~ One[Str], 'and no other';
ok $mixed.does(One[Int]), '.does of the value';
sub takes(One[Int] $x) { 'taken' }
is takes($mixed), 'taken', 'as an argument';
ok (5 but Fwd[Int]) ~~ One[Int], 'a parameterized role mixed in';

# The core roles
role Listy[::T] does Positional[T] { }
class Ints does Listy[Int] { }
ok Ints ~~ Positional[Int], 'Positional through a role';
nok Ints ~~ Positional[Str], 'of that type only';
ok Listy[Int].new ~~ Positional[Int], 'a punned role';
ok Listy[Int] ~~ Positional[Int], 'a curried role';
nok Listy[Int] ~~ Positional[Str], 'of that type only';
sub ints(Int @x) { 'ints' }
is ints(Ints.new), 'ints', 'binds to a typed array parameter';
class Direct does Positional[Int] { }
ok Direct.new ~~ Positional[Int], 'Positional composed directly';
ok Direct ~~ Positional[Cool], 'a wider element type';
role Mappy does Associative[Int, Str] { }
role OneValue[::T] does Associative[T] { }
sub intmap(Int %x) { 'intmap' }
is intmap(OneValue[Int].new), 'intmap', 'binds to a typed hash parameter';
class Map2 does Mappy { }
ok Map2 ~~ Associative[Int, Str], 'Associative with a key type';
nok Map2 ~~ Associative[Int, Int], 'and no other key type';

# Nothing derives from a role
role Plain { }
class HasPlain does Plain { }
nok HasPlain.isa(Plain), '.isa of a role the class does';
nok HasPlain.new.isa(Plain), '.isa of an instance';
nok Plain.isa(Plain), '.isa of the role itself';
ok One[Int].isa(Any), 'a curried role is an Any';
nok HasPlain.^isa(Plain), '.^isa';

# A lexical class of a class body is no symbol of the class
class Outer { my class Hidden { method x { 1 } }; method inside { Hidden.x } }
is Outer.inside, 1, 'the body sees its own class';
nok (try Outer::Hidden.x).defined, 'code outside does not';

throws-like 'role Bad { has Int $.a = "x" }', X::TypeCheck::Attribute::Default,
    'a default of a wrong type in a role';
