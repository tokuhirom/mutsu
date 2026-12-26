use v6;
use Test;

# A type that a class or role declares in its body is what the body's routines
# name by its short name, also where the code around declares another type of
# that name (https://github.com/tokuhirom/mutsu/issues/24295). And a role's own
# type leaves the outer one alone. Identical under raku.

plan 28;

my class In { method v { 1 } }

class H {
    my class In { method v { 2 } }
    method bare     { In.v }
    method name     { In.^name }
    method declared { my In $x .= new; $x.v }
    method closure  { { In.v }() }
    method nested   { sub g { sub h { In.v }; h }; g }
    method returns(--> In) { In.new }
    method takes(In $x) { $x.v }
    method smart    { In.new ~~ In }
    method evaled   { EVAL 'In.v' }
    method scalar   { my $In = 3; In.v }
    method nearer   { my class In { method v { 3 } }; In.v }
    method term(\In) { In }
    method capture(::In $x) { In.^name }
    has $.attribute = In.v;
    sub f { In.v }
    method in-sub { f }
}

is H.bare, 2, 'in a method';
is H.name, 'H::In', 'the name of the type';
is H.declared, 2, 'as the type of a variable';
is H.closure, 2, 'in a closure of the method';
is H.nested, 2, 'in a sub of a sub of the method';
is H.returns.v, 2, 'as a return type';
is H.takes(H.returns), 2, 'as the type of a parameter';
dies-ok { H.takes(In.new) }, 'which refuses the outer type';
ok H.smart, 'in a smartmatch';
is H.evaled, 2, 'in an EVAL';
is H.scalar, 2, 'beside a scalar of the name';
is H.nearer, 3, 'a type of the method is nearer';
is H.term(7), 7, 'so is a sigilless parameter';
is H.capture(7), 'Int', 'and a type capture';
is H.new.attribute, 2, "in an attribute's default";
is H.in-sub, 2, 'in a sub of the class';
is In.v, 1, 'the outer type outside';

class OfOur { our class In { method v { 4 } }; method m { In.v } }
is OfOur.m, 4, 'an `our` class';
class OfRole { my role In { method v { 5 } }; method m { In.v } }
is OfRole.m, 5, 'a role';
class OfSubset { my subset In of Int; method m { 3 ~~ In } }
ok OfSubset.m, 'a subset';

role R { my class In { method v { 6 } }; method m { In.v } }
class C does R { }
class D does R { }
is C.m, 6, "a role's method";
is D.m, 6, 'in each class that does the role';
my role Lexical { my role In { method v { 7 } }; method m { In.v } }
is (class { } but Lexical).m, 7, 'a lexical role mixed in';

grammar Digits { token t { b } }
role WithGrammar { my grammar Digits { token t { a+ } } }
class E does WithGrammar { }
is 'aab' ~~ /<.Digits::t>/, 'b', "a role's grammar leaves the outer one alone in a regex";
is Digits.^name, 'Digits', 'and as a term';

# A type of the body in an attribute of its own type, in a role's attribute,
# and in the attribute of a class nested in the body.
class Typed { my class In { method v { 2 } }; has In $.a = In.new }
is Typed.new.a.v, 2, 'an attribute of that type';
role WithDefault { my class In { method v { 2 } }; has $.a = { In.v }() }
is WithDefault.new.a, 2, "in the default of a role's attribute";
class Around { my class In { method v { 2 } }; class Inner { has $.a = In.v } }
is Around::Inner.new.a, 2, 'in the default of a nested class';
