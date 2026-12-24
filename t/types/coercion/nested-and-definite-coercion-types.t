use Test;

# `Str(Num(S))` takes a Str as it is, and a subset of `Str:D(Any)` refuses a
# coercion that gives a type object.

plan 13;

class Source {
    method Num { 2.5e0 }
    method Rat { 2.5 }
    method Str { die 'not straight to Str' }
}

my Str(Num(Source)) $v;
$v = Source.new;
is-deeply $v, '2.5', 'both coercions run';
$v = 3.5e0;
is-deeply $v, '3.5', 'a value of the middle type goes through the outer one';
$v = 'text';
is-deeply $v, 'text', 'a value of the last type is taken as it is';
throws-like { $v = 42 }, X::TypeCheck::Assignment, 'any other value is refused';
is-deeply $v, 'text', 'and the variable keeps its value';

sub nested(Str(Rat(Source)) $p) { $p }
is-deeply nested(Source.new), '2.5', 'a parameter runs both coercions';
is-deeply nested('text'), 'text', 'a parameter takes a value of the last type';

class Bad { method Str { Str } }

subset OfDefinite of Str:D(Any);
sub subset-param(OfDefinite $s) { $s }
is-deeply subset-param(4), '4', 'a subset of a definite coercion type coerces';
is-deeply subset-param('s'), 's', 'and takes a value of the type';
dies-ok { subset-param(Bad.new) }, 'and refuses a coercion that gives a type object';

subset DefiniteInt of Int:D(Any);
class BadInt { method Int { Int } }
sub int-param(DefiniteInt $i) { $i }
is-deeply int-param('3'), 3, 'the same for Int';
dies-ok { int-param(BadInt.new) }, 'a type object from Int is refused';

subset Plain of Int(Any);
sub plain-param(Plain $i) { $i }
is-deeply plain-param(BadInt.new), Int, 'without :D the type object passes';
