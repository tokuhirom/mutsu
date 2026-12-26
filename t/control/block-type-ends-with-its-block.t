use Test;

# A type declared with `my` in a block is unknown after it, when the program is
# compiled (#24254).

plan 10;

for 'my class P { }', 'my role P { }', 'my subset P of Int', 'my enum P <a b>' -> $decl {
    throws-like "\{ $decl }; P", X::Undeclared::Symbols, "after \{ $decl }";
}
throws-like 'sub f { my class P { } }; P', X::Undeclared::Symbols, 'one of a routine';
throws-like 'my $ran = 1; { my class P { } }; $ran = P; ', X::Undeclared::Symbols, 'as a value';

lives-ok { EVAL '{ my class P { }; { P } }' }, 'a nested block sees it';
lives-ok { EVAL '{ class P { } }; P' }, 'an `our` class is seen after its block';
is EVAL('module M { my class P is export { method m { 3 } } }; import M; P.m'), 3, 'an exported one, imported';
is EVAL('class A { my class P { method m { 4 } }; method c { P.m } }; A.c'), 4, 'in a method of the class around it';
