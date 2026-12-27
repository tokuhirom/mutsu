use v6;
use Test;

# Small parse rows of rakudo's own tests.

plan 11;

my class A { method f(|c) { c } }
sub f(|) { }
is f(A: 1; 2).raku, '\((1,), (2,))', 'an invocant colon after a type is no label';

throws-like 'my ::?FOO $x', X::NoSuchSymbol, 'an unknown pseudo type of a variable';
throws-like 'sub g(::?FOO $x) { }', X::NoSuchSymbol, 'of a parameter';
throws-like 'class { has ::?FOO $.x }', X::NoSuchSymbol, 'of an attribute';
throws-like 'sub g(--> ::?FOO) { }', X::NoSuchSymbol, 'of a return value';

dies-ok { EVAL 'my @a[2] := [1, 2]' }, 'a shaped array takes no bind';

my @s;
EVAL 'use isms <Perl5>; for (1; 2; 3) { @s.push($_) }';
is-deeply @s, [1, 2, 3], 'use isms <Perl5> keeps the list of a for';

is Array[Int]().^name, 'Array[Int](Any)', 'a coercion type of a parameterized type';
is Hash[Int]().^name, 'Hash[Int](Any)', 'and of a hash';
throws-like 'use v5-dashed-nowhere', X::CompUnit::UnsatisfiedDependency, 'v5-… is a module name';
is Array[Int](1, 2).raku, 'Array[Int].new(1, 2)', 'a call with arguments still constructs';
