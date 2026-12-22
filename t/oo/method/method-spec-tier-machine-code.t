use Test;

# ADR-22989 N2: a specialized method body that has run often enough runs as
# machine code. The ops it emits itself (small Int and Num arithmetic and
# comparisons, `!`, branches, `my` stores of plain numbers) must answer
# exactly as the executor does, also at the edges where they hand the op
# back to it (an Int past 48 bits, a NaN, a Str operand, a mixed Int/Num).

plan 13;

# Each method makes a call, which keeps it off the leaf method kernel, so
# it runs as a specialized body.
class Acc {
    method one() { 1 }
    method step($a, $b) {
        my $o = self.one;
        $a + $b < $a - $b ?? $a * $b * $o !! $a + $b - $a * $b
    }
    method eq($a, $b) { my $o = self.one; $a * $o == $b }
    method ne($a, $b) { my $o = self.one; $a * $o != $b }
    method lt($a, $b) { my $o = self.one; $a * $o <  $b }
    method le($a, $b) { my $o = self.one; $a * $o <= $b }
    method gt($a, $b) { my $o = self.one; $a * $o >  $b }
    method ge($a, $b) { my $o = self.one; $a * $o >= $b }
    method cmp($a, $b) {
        (self.eq($a, $b), self.ne($a, $b), self.lt($a, $b),
         self.le($a, $b), self.gt($a, $b), self.ge($a, $b))
    }
    method add-k($a, :$k = 0) { my $o = self.one; $a * $o + $k }
    method flip($x) { my $o = self.one; !($x * $o > 0) }
    method count-up($n) {
        my $sum = 0;
        for ^$n -> $i {
            $sum = $sum + $i;
        }
        $sum
    }
}

my $a = Acc.new;
# Warm every method past the lowering threshold.
for ^1000 -> $k {
    $a.step($k, 3);
    $a.cmp($k, 7);
    $a.flip($k - 500);
    $a.count-up(5);
    $a.add-k($k);
}

is $a.step(10, 3), 13 - 30, 'Int arithmetic';
is $a.step(-1, -3), 3, 'the other branch';
is $a.step(1.5e0, 0.5e0), 2e0 - 0.75e0, 'Num arithmetic';
is $a.step(2**46, -2**46), -2**92, 'an Int product past 48 bits widens';
is $a.step(9223372036854775807, 1), 9223372036854775808 - 9223372036854775807,
    'an Int past 64 bits widens';
is-deeply $a.cmp(3, 5), (False, True, True, True, False, False), 'Int comparisons';
is-deeply $a.cmp(NaN, NaN), (False, True, False, False, False, False),
    'NaN compares false except under !=';
is-deeply $a.cmp(2, 2e0), (True, False, False, True, False, True),
    'a mixed Int/Num pair';
is-deeply ($a.flip(3), $a.flip(-3)), (False, True), '! of a comparison';
is $a.count-up(100), 4950, 'a loop over plain `my` numbers';
is $a.step("4", "2"), 6 - 8, 'Str operands take the general path';
is $a.add-k(:k(2), 5), 7, 'a named argument before the positional one';
is $a.add-k(5e0), 5e0, 'a Num argument';
