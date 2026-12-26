use v6;
use Test;

# `Int:D(Str)` and `Int:D("5")` in an expression, where only a parameter's
# type could be spelled so.

plan 21;

is Int:D(Str).^name, 'Int:D(Str)', 'a definite type and a type object: a coercion type';
is Int:U(Str).^name, 'Int:U(Str)', 'with :U';
is Int:_(Str).^name, 'Int(Str)', 'the smiley :_ says nothing';
is Int:D(Str:D).^name, 'Int:D(Str:D)', 'a definite source';
is Array:D(List).^name, 'Array:D(List)', 'a container type';
is (Int:D(Str), Int(Str)).map(*.^name).join(' '), 'Int:D(Str) Int(Str)', 'in a list';
ok 5 ~~ Int:D(Str), 'as the right side of a smartmatch';

ok Int:D("5") === 5, 'called with a value it coerces';
ok (Int:D)("5") === 5, 'called through parentheses';
ok Int:_("5") === 5, 'with :_';
ok Int:D(5) === 5, 'a value of the type stays as it is';
is Str:D(4.5), '4.5', 'to Str';
is Array:D((1, 2)).raku, '[1, 2]', 'to Array';
throws-like { Int:U("5") }, X::Coerce::Impossible, 'no object is undefined',
    message => "Impossible coercion from 'Str' into 'Int:U': method Int returned an instance of Int";
throws-like { Int:D(5, :a) }, X::Coerce::Impossible, 'named arguments are refused',
    message => "Impossible coercion from 'Int' into 'Int:D': named arguments passed";

class Called { method CALL-ME($x) { "called $x" } }
is Called:D(4), 'called 4', 'the CALL-ME of a class';
role CalledRole { method CALL-ME($x) { "role $x" } }
is CalledRole:D(4), 'role 4', 'the CALL-ME of a role';
class Coerced { has $.v; method COERCE($v) { self.new(:$v) } }
is Coerced:D(4).v, 4, 'the COERCE of a class';
is Coerced:D(Int).^name, 'Coerced:D(Int)', 'and its coercion type';
class Outer::D { }
is Outer::D:D(Int).^name, 'Outer::D:D(Int)', 'a type whose name ends in D';
subset Large of Int where * > 3;
is Large:D(5), 5, 'a subset';
