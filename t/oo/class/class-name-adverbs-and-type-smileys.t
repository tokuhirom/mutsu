use v6.d;
use Test;

# Adverbs a type name does not take (#23519).
my @smileys = 'my Str:Dx $a', 'my Str:D-x $a', 'my Int:Zz $a', 'class A1 { has Int:Q $.a }',
    'sub f(Int:Dx $a) { }', 'sub f(--> Int:Dx) { }', 'sub f() returns Int:Q { }',
    'subset S2 of Int:Q', 'Int:Q', 'Int:Dx';
my @names = 'role A3:U { }', 'class A4:D { }', 'module A5:D { }', 'grammar A6:_ { }',
    'package A7:D { }', 'role A8:D[::T] { }';
plan @smileys + @names + 4;

for @smileys -> $code {
    throws-like { EVAL $code }, X::InvalidTypeSmiley, $code;
}
for @names -> $code {
    throws-like { EVAL $code }, X::Syntax::Type::Adverb, $code;
}
is-deeply EVAL('my Int:D $a = 3; $a'), 3, 'a `:D` smiley';
is-deeply EVAL('my Array:D[Int] $a = Array[Int].new(1); $a.elems'), 1, 'before type arguments';
ok EVAL('5 ~~ Int:D && Int ~~ Int:U'), 'smileys in a term';
is EVAL('class A9:ver<1.2>:auth<x> { }; A9.^auth'), 'x', '`:ver` and `:auth` on a class name';
