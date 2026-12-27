use v6;
use Test;

# A method belongs to its class: a call of its name as a routine names nothing,
# and the unit does not compile (#24774).

plan 22;

sub refused(Str $code, Str $what) {
    throws-like $code, X::Undeclared::Symbols, $what, message => /'Undeclared routine' .* 'area'/;
}

refused 'class C { method area { 5 }; method n { area() } }', 'a call in another method';
refused 'class C { method area { 5 }; method n { area } }', 'without parentheses';
refused 'class C { method n { area() }; method area { 5 } }', 'before the method';
refused 'class C { method area { area() } }', 'a call in the method itself';
refused 'class C { area; method area { 1 } }', 'in the class body';
refused 'class C { method area { 1 } }; area()', 'after the class';
refused 'class C { submethod area { 1 }; method n { area() } }', 'a submethod';
refused 'class C { multi method area(Int) { 1 }; method n { area(1) } }', 'a multi method';
refused 'role R { method area { 1 }; method n { area() } }', 'a method of a role';
refused 'role R { method area { ... }; method n { area() } }', 'a required method';
refused 'grammar G { token area { a }; method n { area() } }', 'a token';
refused 'grammar G { rule area { a }; token n { { area() } } }', 'a rule, called in a code block';

# What does declare a routine of that name.
is EVAL('my class C { my method area { 5 }; method n { area(self) } }; C.n'), 5, '`my method`';
is EVAL('my class C { our method area { 5 }; method n { area(self) } }; C.n'), 5, '`our method`';
is EVAL('my class C { sub area { 6 }; method area { area() } }; C.area'), 6,
    'a sub beside the method';
is EVAL('sub area { 7 }; my class C { method area { area() } }; C.area'), 7, 'a sub outside';
is EVAL('my class C { method area(&area) { area() } }; C.area({ 8 })'), 8, 'a parameter';
is EVAL('my class C { method area { my &area = { 9 }; area() } }; C.area'), 9, 'a `my &area`';
is EVAL('my class C { method uc { uc("a") } }; C.uc'), 'A', 'a routine of the core';
is EVAL('my class C { method area { 3 }; method n { self.area + $.area } }; C.n'), 6,
    'the calls on the object';
is EVAL('constant area = 4; my class C { method area { area } }; C.area'), 4, 'a constant';
ok EVAL('my regex area { b }; so "b" ~~ /<area>/'), 'a `my regex`';
