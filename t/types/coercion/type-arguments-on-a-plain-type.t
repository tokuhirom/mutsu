use v6;
use Test;

# A type that takes no parameters is refused with type arguments when the
# declaration is compiled (#23190): an enum, a subset, or a constant that
# names a plain type, as a class is.

plan 13;

sub refused($code, $name) {
    throws-like $code, X::NotParametric, "$code",
        message => /^ "$name cannot be parameterized"/;
}

refused 'constant K = Int; my K[Int] $x', 'Int';
refused 'constant T = Str; constant U = T; my U[Int] $x', 'Str';
refused 'enum E <a b>; my E[Int] $x', 'E';
refused 'subset S of Int; my S[Int] $x', 'S';
refused 'subset S of Array; my S[Int] $x', 'S';
refused 'enum E <a>; sub f(E[Int] $x) { }', 'E';
refused 'class A { subset S of Int; has S[Int] $.x }', 'A::S';
refused 'class A { subset S of Int }; my A::S[Int] $x', 'A::S';

# A type that does take them, whatever else has the name elsewhere.
lives-ok { EVAL 'constant K = Array; my K[Int] $x' }, 'a constant naming Array';
lives-ok { EVAL '{ my subset S of Int }; my role S[::T] { }; my S[Int] $x' },
    'a role after a block with a subset of the name';
lives-ok { EVAL 'my subset S of Int; { my role S[::T] { }; my S[Int] $x }' },
    'a role in a block, under a subset of the name';
lives-ok { EVAL 'class Aa { subset S of Int }; my role S[::T] { }; my S[Int] $x' },
    'a role beside a class with a subset of the name';
is EVAL('constant T = Int; my Array[T] $x = Array[T].new(1, 2); $x.elems'), 2,
    'such a constant as the argument';
