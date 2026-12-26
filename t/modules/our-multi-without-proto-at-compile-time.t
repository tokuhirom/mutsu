use v6;
use Test;

# `our multi sub` without a `proto` in its own scope is refused when the program
# is compiled, wherever it stands, and not when the declaration is reached.

plan 11;

for (
    'our multi f($x) { 1 }'                               => 'in the unit',
    'if 0 { our multi sub f($x) { 1 } }'                  => 'in a block that never runs',
    'sub g { our multi f($x) { 1 } }'                     => 'in a routine that is not called',
    'module M { our multi f($x) { 1 } }'                  => 'in a module',
    'our proto f(|) {*}; { our multi f($x) { 1 } }'       => 'the proto is further out',
    'our multi f($x) { 1 }; our proto f(|) {*}'           => 'the proto comes later',
    'our sub f() { }; our multi f($x) { 1 }'              => 'beside an only sub',
) {
    throws-like 'BEGIN { }; ' ~ .key, X::Declaration::Scope::Multi,
        scope => 'our', declaration => 'multi', "refused: {.value}";
}

is EVAL('our proto h(|) {*}; our multi h($x) { $x + 1 }; h(1)'), 2, 'with an our proto';
is EVAL('proto k(|) {*}; our multi k($x) { $x + 1 }; k(1)'), 2, 'with a lexical one';
is EVAL('module N { our proto f(|) {*}; our multi f($x) { $x + 1 } }; N::f(1)'), 2, 'in a module';
is EVAL('class A { our multi method f($x) { $x + 1 } }; 3'), 3, 'a method is no candidate of a sub';
