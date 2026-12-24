use v6.d;
use Test;

# Two declarations of one name in a class or role body (#23519).
plan 8;

throws-like { EVAL 'class A1 { method m { 1 }; method m { 2 } }' }, X::Method::Duplicate,
    'two `method m` in one class';
throws-like { EVAL 'role R2 { method m { 1 }; method m { 2 } }' }, X::Method::Duplicate,
    'two `method m` in one role';
throws-like { EVAL 'grammar G3 { method m { 1 }; method m { 2 } }' }, X::Method::Duplicate,
    'two `method m` in one grammar';
dies-ok { EVAL 'class A4 { method !p { 1 }; method !p { 2 } }' }, 'two private methods of one name';
dies-ok { EVAL 'class A5 { has $.x; has $.x }' }, 'two attributes of one name';
is EVAL('class A6 { method m { 1 }; method !m { 2 }; method t { self.m ~ self!m } }; A6.t'), '12',
    'a public and a private method share a name';
is EVAL('class A7 { multi method m(Int) { "i" }; multi method m(Str) { "s" } }; A7.m(1) ~ A7.m("a")'), 'is',
    'multi candidates share a name';
is EVAL('class A8 { method m { 1 } }; class B8 is A8 { method m { 2 } }; B8.m'), 2,
    'a child class overrides the method';
