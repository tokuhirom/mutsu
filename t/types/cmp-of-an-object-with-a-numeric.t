use Test;

# `cmp` asks a `Real` for its number. An object that only has a `Numeric` method
# is compared by its string, and so is its place in a range, unless it is `Cool`.

plan 12;

class N { method Numeric { 3 } }
class S { has $.v; method Numeric { $.v }; method Str { "s$.v" } }
class C is Cool { method Numeric { 3 }; method Str { "x" } }

is N.new cmp 1, More, 'an object after a smaller number';
is N.new cmp 5, More, '... and after a greater one: its name is compared';
is 5 cmp N.new, Less, '... from the other side';
nok N.new ~~ 1..5, 'its Numeric does not place it in a range';
nok (1..5).ACCEPTS(N.new), '... nor by ACCEPTS';
is (S.new(v => 9), S.new(v => 10)).sort.map(*.v).join(' '), '10 9', 'sort compares strings';

is C.new cmp 5, More, 'cmp of a Cool object is by its string too';
ok C.new ~~ 1..5, 'a range of numbers asks a Cool object for its number';
nok C.new ~~ 4..5, '... which can be outside';
ok C.new ~~ 1.5..5, '... for a range of rationals';
ok C.new ~~ 1..*, '... for an open range';
ok C.new ~~ 'a'..'z', 'a range of strings compares its string';
