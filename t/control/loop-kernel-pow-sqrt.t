# `$x ** k` (a constant Int exponent) and `.sqrt` inside a native loop
# kernel: the same answers as the generic path, including an overflow that
# leaves the kernel for a big integer.
use Test;

plan 10;

{ my $s = 0; for ^100 { $s += ($_ - 3) ** 2 }; is $s, (^100).map({ ($_ - 3) ** 2 }).sum, 'Int ** 2' }
{ my $s = 0; for ^20 { $s += $_ ** 3 }; is $s, 36100, 'Int ** 3' }
{ my $s = 0; for ^10 { $s += $_ ** 0 }; is $s, 10, 'Int ** 0' }
{ my $s = 0; for ^10 { $s += $_ ** 1 }; is $s, 45, 'Int ** 1' }
{ my $s = 0; for 1..40 { $s += $_ ** 30 }; is $s, (1..40).map(* ** 30).sum, 'Int ** 30 overflows into a big integer' }
{ my $s = 0; for ^50 { $s += (-$_) ** 3 }; is $s, -(^50).map(* ** 3).sum, 'a negative base' }
{ my $s = 0e0; for ^1000 { $s += ($_ * $_ + 1).sqrt }; is-approx $s, (^1000).map({ ($_ * $_ + 1).sqrt }).sum, 'Int.sqrt' }
{ my $s = 0e0; for ^100 { $s += ($_ + 0.5e0).sqrt }; is $s, (^100).map({ ($_ + 0.5e0).sqrt }).sum, 'Num.sqrt' }
{ my $s = 0e0; my $i = 0; while $i < 10 { $s += ($i * 2) .sqrt; $i++ }; is $s, (^10).map({ ($_ * 2).sqrt }).sum, 'sqrt in a while loop' }
{ my $s = 0e0; for ^3 { $s += (-1 - $_).sqrt }; ok $s.isNaN, 'the root of a negative number is NaN' }
