use Test;

# The declarators of types share one namespace: a second declaration of a name
# in the same scope is X::Redeclaration whatever its kind (#23323).

plan 22;

sub refused($code) {
    throws-like $code, X::Redeclaration, $code;
}

refused 'class A1 {}; subset A1 of Int;';
refused 'subset A2 of Int; class A2 {}';
refused 'class A3 {}; role A3 {}';
refused 'class A4 {}; enum A4 <a b>;';
refused 'subset A5 of Int; subset A5 of Str;';
refused 'role A6 {}; subset A6 of Int;';
refused 'enum A7 <a b>; subset A7 of Int;';
refused 'enum A8 <a b>; enum A8 <c d>;';
refused 'constant A9 = 3; class A9 {}';
refused 'subset B1 of Int; constant B1 = 3;';
refused 'my class B2 {}; my subset B2 of Int;';
refused 'subset B3 of Int; grammar B3 {}';

# What stays legal.
lives-ok { EVAL 'class C1 {...}; class C1 {}' }, 'a stubbed class';
lives-ok { EVAL 'role C2[::T] {}; role C2[::T, ::U] {}' }, 'the variants of a role';
lives-ok { EVAL 'class C3 {}; { my subset C3 of Int; }' }, 'a lexical type of an inner block';
lives-ok { EVAL '{ my class C4 {} }; { my subset C4 of Int; }' }, 'sibling blocks';
lives-ok { EVAL 'package C5 { class T {} }; class T {}' }, 'another package';
lives-ok { EVAL 'package C6 { class T {} }; package C7 { subset T of Int }' }, 'two packages';
lives-ok { EVAL 'class C8 {}; sub C8 { 3 }' }, 'a routine';
lives-ok { EVAL 'subset Int of Str;' }, 'a core type';
is EVAL('constant C9 = 3; { constant C9 = 4; C9 }'), 4, 'a constant of an inner block';
is EVAL('my constant cn = "D1"; class ::(cn) { method v { 5 } }; D1.v'), 5,
    'a class named by a constant';
