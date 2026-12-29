# A long decimal is a Rat whose numerator does not fit 64 bits. Arithmetic and
# comparisons of one with a Num stay in the compiled body (ADR-22989).
use Test;

plan 16;

my $big = 0.447213595499957939281834733746255247088;
my $fat = FatRat.new(10 ** 30 + 1, 10 ** 30);

class Shift {
    has %.calc;
    method points(@point) {
        my %calc = self.calc;
        my @r = @point.kv.map(-> $i, $p { %calc<min>[$i] + ($p * %calc<length>[$i]) });
        @r
    }
    method sum($a, $b) { $a + $b }
    method diff($a, $b) { $a - $b }
    method quot($a, $b) { $a / $b }
    method less($a, $b) { $a < $b }
    method same($a, $b) { $a == $b }
}

my $s = Shift.new(calc => %(length => [2e0, 4e0], min => [1e0, 0e0]));
my (@num, @mixed);
for ^100 {
    @num = $s.points([.5e0, .25e0]);
    @mixed = $s.points([$big, .25e0]);
}
is-deeply @num, [2e0, 1e0], 'the block with Nums';
is-deeply @mixed, [1e0 + $big * 2e0, 1e0], 'the block with a long decimal';
is @mixed[0].^name, 'Num', 'its result is a Num';
is-deeply $s.points([$big, $big])[1], $big.Num * 4e0, 'as the Num of the decimal computes';

sub last-of(&code) { my $r; $r = code() for ^100; $r }

is-deeply last-of({ $s.sum($big, 1e0) }), $big.Num + 1e0, 'decimal + Num';
is-deeply last-of({ $s.sum(1e0, $big) }), 1e0 + $big.Num, 'Num + decimal';
is-deeply last-of({ $s.diff($big, 1e0) }), $big.Num - 1e0, 'decimal - Num';
is-deeply last-of({ $s.quot($big, 2e0) }), $big.Num / 2e0, 'decimal / Num';
is-deeply last-of({ $s.sum($fat, 1e0) }), 2e0, 'a FatRat + Num is a Num';
is last-of({ $s.sum($big, 1) }), 1 + $big, 'decimal + Int is exact';
is last-of({ $s.sum($fat, 1) }).^name, 'FatRat', 'a FatRat + Int stays a FatRat';
is-deeply last-of({ $s.less($big, 1e0) }), True, 'decimal < Num';
is-deeply last-of({ $s.less(1e0, $big) }), False, 'Num < decimal';
is-deeply last-of({ $s.less($big, NaN) }), False, 'decimal < NaN';
is-deeply last-of({ $s.same($big, $big.Num) }), True, 'decimal == its Num';
is-deeply last-of({ $s.sum($big, Inf) }), Inf, 'decimal + Inf';
