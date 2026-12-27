use v6;
use Test;

# `"&A::f()"` in a string calls the code object of the qualified name, as
# `"&f()"` calls that of a plain one.

plan 14;

class A {
    our sub f($x = 3) { $x }
    our sub two-words() { 'tw' }
    our sub list() { [5, 6] }
    our &g = { 'g' };
    class B { our sub f() { 'B' } }
}
sub f() { 'plain' }

is "a &A::f() b", 'a 3 b', 'a call among text';
is "&A::f(4)", '4', 'with an argument';
is "&A::two-words()", 'tw', 'a name with a hyphen';
is "&A::list()[1]", '6', 'a subscript of the answer';
is "&A::f.name()", 'f', 'a method of the code object';
is "&A::g()", 'g', 'a code variable of the package';
is "&A::B::f()", 'B', 'a nested package';
is "&::A::f()", '3', 'a leading ::';
is "&::('f')()", 'plain', 'a symbolic name';
is qq:!f/&A::f()/, '&' ~ 'A::f()', 'not with :!f';

is "&A::f", '&' ~ 'A::f', 'without a call it is text';
is "&A::f.name", '&' ~ 'A::f.name', 'also with a method name';
is "&A::f ()", '&' ~ 'A::f ()', 'a space ends it';
is "a && b::c()", 'a ' ~ '&& b::c()', 'an ampersand before a space is text';
