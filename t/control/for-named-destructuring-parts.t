use Test;

# `-> (:$key, :$value)` on a loop binds the named arguments of the value's
# Capture: a Hash's elements, a Pair's parts, an object's public attributes.

plan 31;

class Point { has $.x = 1; has $.y = 2; has $!hidden = 3; method z { 9 } }
class Loud  { has $.x = 1; method x { 'from the accessor' } }

for ({ keys => 1, values => 2 },) -> (:$keys, :$values) {
    is $keys, 1, 'a Hash element named as a method of Hash is the element';
    is $values, 2, 'and so is the next one';
}
for ({ elems => 5 },) -> (:$elems) { is $elems, 5, 'an element named elems' }
for ({ a => 5 },) -> (:$a, :$b) {
    is $a, 5, 'an element that is there';
    nok $b.defined, 'an element that is not there is undefined';
    is $b.raku, 'Mu', 'and is Mu, as an omitted parameter of a block';
}
for ({ a => 5 },) -> (:$a, :$keys = 7) { is $keys, 7, 'the default of an absent element named as a method' }
for ({ a => 5, keys => 0 },) -> (:$a, :$keys = 7) { is $keys, 0, 'no default for an element that is there' }

for ((a => 1), (b => 2)) -> (:$key, :$value) {
    is $key ~ $value, <a1 b2>[$value - 1], "the parts of the Pair $key";
}
for ((5 => 6),) -> (:$key, :$value) { is-deeply ($key, $value), (5, 6), 'a Pair whose key is no Str' }
for ((a => 1),) -> (:$key, :$value, :$antipair) { nok $antipair.defined, 'a method of Pair is no part of it' }
for ((a => 1),) -> (:key($k), :value($v)) { is "$k$v", 'a1', 'renamed parts' }
{
    my %h = a => 1;
    for %h -> (:$key, :$value) { is "$key$value", 'a1', 'the pairs of a Hash' }
}

for ((a => 1, b => 2),) -> (:$a, :$b) { is-deeply ($a, $b), (1, 2), 'a List of Pairs gives its named part' }
for (\(1, :b(2)),) -> ($a, :$b) { is-deeply ($a, $b), (1, 2), 'a Capture gives both' }

for (Point.new,) -> (:$x, :$y) { is-deeply ($x, $y), (1, 2), 'the public attributes of an object' }
for (Point.new,) -> (:$x, :$y, :$z) { nok $z.defined, 'a method is no named argument' }
for (Point.new,) -> (:$x, :$y, :$z = 4) { is $z, 4, 'and leaves the default' }
for (Loud.new,) -> (:$x) { is $x, 'from the accessor', 'an attribute is read through its accessor' }

for ({ a => [1, 2] },) -> (:@a) { is @a.elems, 2, 'an array part' }
{
    my %h = a => [1, 2];
    for (%h,) -> (:@a) { @a.push: 3 }
    is %h<a>.elems, 3, 'an array part is the element itself';
    my %n = keys => 1;
    for (%n,) -> (:$keys) { throws-like { EVAL 'for ({k => 1},) -> (:$k) { $k = 2 }' }, X::AdHoc, 'a part is read-only' }
}

throws-like { for ({ a => 5 },) -> (:$a, :$keys!) { } }, X::AdHoc, message => /'keys'/, 'a required part that is absent';
throws-like { for ({ a => 5, c => 1 },) -> (:$a) { } }, X::AdHoc, message => /"'c'"/, 'an element no parameter takes';
throws-like { for ((a => 1),) -> (:$key) { } }, X::AdHoc, message => /"'value'"/, 'a Pair part no parameter takes';

given { keys => 3 } -> (:$keys) { is $keys, 3, 'the same for given' }
with { keys => 3 } -> (:$keys) { is $keys, 3, 'and for with' }

{
    my @seen;
    for (a => 1), (b => 2) { @seen.push: .key }
    'ab' ~~ / $<l>=a $<r>=b /;
    for ($/,) -> (:$l, :$r) { @seen.push: "$l$r" }
    is-deeply @seen, ['a', 'b', 'ab'], 'the named captures of a Match';
}

{
    my $v = 1;
    my $pair = k => $v;
    my sub take-apart((:$key, :$value)) { $v++; $value }
    is take-apart($pair), 1, 'a part of a sub parameter is what the variable held';
    my sub alias((:$key, :$value! is rw)) { $value = 5 }
    alias($pair);
    is $v, 5, 'an is rw part is the variable';
}
