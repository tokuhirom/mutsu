use Test;
use NativeCall;

plan 7;

# Rakudo's `eqv` for two defined objects: the same `.WHAT` and equal `.raku`.
# A CStruct's fields live in native memory and each object owns a different
# body, so two structs with equal fields are `eqv` (#20185, the
# Math::SparseMatrix::Native `is-deeply $m[2], $m.row-at(2)` test). Each
# expected value is rakudo 2026.11's.

class S is repr('CStruct') {
    has int32 $.n;
    has num64 $.v;
}
class T is repr('CStruct') {
    has int32 $.n;
    has num64 $.v;
}

ok S.new(n => 1, v => 2e0) eqv S.new(n => 1, v => 2e0), 'equal fields are eqv';
nok S.new(n => 1) eqv S.new(n => 2), 'a different field is not';
my $s = S.new(n => 1);
ok $s eqv $s, 'an object is eqv itself';
nok S.new(n => 1) eqv T.new(n => 1), 'another class with the same fields is not';
ok [S.new(n => 3)] eqv [S.new(n => 3)], 'inside an Array';

my $w = S.new(n => 5);
$w.n;    # an accessor read keeps the comparison on the body
ok $w eqv S.new(n => 5), 'after an accessor read';
is-deeply S.new(n => 4, v => 1e0), S.new(n => 4, v => 1e0), 'is-deeply';
