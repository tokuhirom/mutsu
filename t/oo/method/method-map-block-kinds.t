# `my @r = @p.kv.map(...)` and `my @r = @p.map(...)` in a compiled method whose
# block meets elements of several types (ADR-22989).
use Test;

plan 12;

class M {
    has %.c;
    method kv(@p) { my @r = @p.kv.map(-> $i, $p { %!c<min>[$i] + ($p * %!c<len>[$i]) }); return @r }
    method one(@p, $k) { my @r = @p.map(-> $p { $p * $k }); return @r }
    method calc { %!c }
    method local(@p) {
        my %calc = self.calc;
        my @r = @p.kv.map(-> $i, $p { %calc<min>[$i] + ($p * %calc<len>[$i]) });
        return @r
    }
}
my $m = M.new(c => { min => (1e0, 2e0, 0e0), len => (3e0, 4e0, 1e0) });
my @r;

sub repeat(&code) { @r = code() for ^300; @r.map(*.raku).join(' ') }

for <kv local> -> $name {
    is repeat({ $m."$name"((0.5, 0.25)) }), '2.5e0 3e0', "$name: Rats";
    is repeat({ $m."$name"((0.5e0, 0.25e0)) }), '2.5e0 3e0', "$name: then Nums";
    is repeat({ $m."$name"((0.5, 0.25e0, 2)) }), '2.5e0 3e0 2e0', "$name: then both and an Int";
    is repeat({ $m."$name"((0.5, 0.25)) }), '2.5e0 3e0', "$name: Rats again";
}
is repeat({ $m.one((1, 2), 2) }), '2 4', 'Ints';
is repeat({ $m.one((1.5, 2), 2) }), '3.0 4', 'a Rat and an Int';
is repeat({ $m.one((1e0, 2, 0.5), 2) }), '2e0 4 1.0', 'three types';
is repeat({ $m.one((1, "3"), 2) }), '2 6', 'a Str';
