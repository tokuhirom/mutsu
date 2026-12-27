use v6;
use Test;

plan 7;

sub one(*&c) { c() }
is one({ 5 }), 5, '*&c takes a block';
dies-ok { one({ 1 }, { 2 }) }, 'only one';

sub array(Str:D @a) { }
sub hash(Int:D %h) { }
is &array.signature.params[0].type.^name, 'Positional[Str]', 'Str:D @a';
is &hash.signature.params[0].type.^name, 'Associative[Int]', 'Int:D %h';

my class Three is Int { method Numeric { die "not asked" } }
ok Three.new(3) ~~ 3, 'an instance of a subclass of Int against a number';
nok Three.new(3) ~~ 4, 'another number';
ok 3 ~~ Three.new(3), 'the other way round';
