use Test;

plan 6;

# An undeclared type used as a type-parameter argument is X::Undeclared::Symbols.
throws-like Q/my Array[Numerix] $x;/, X::Undeclared::Symbols,
    'undeclared type arg in a variable declaration',
    gist => /Numerix/;
throws-like 'sub f(Array[NoSuchT] $x) { }', X::Undeclared::Symbols,
    'undeclared type arg in a parameter';

# Declared / built-in type args are fine. A type declared further down is not
# visible yet, as in rakudo; a forward stub declares it (#20084).
{
    lives-ok { EVAL 'my Array[Int] @a;' }, 'built-in type arg is allowed';
    lives-ok { EVAL 'class C { }; my Array[C] @a;' },
        'declared-class type arg is allowed';
    throws-like 'my Array[D] @a; class D { }', X::Undeclared::Symbols,
        'a type declared further down is not visible yet';
    lives-ok { EVAL 'class E { ... }; my Array[E] @a; class E { }' },
        'a forward stub declares it';
}
