# `Rat` values inside a native loop kernel (ADR-22521): `+ - *`, comparisons,
# `.numerator` / `.denominator`, and the bail when a part leaves 64 bits all
# give the generic path's answers. Each loop runs long enough for the kernel
# to take it over on the retry after its first iterations.
use Test;

plan 14;

{ my $t = 0; my $d = 0; for 1..2000 { my $r = 0.01 * ($_ % 97); $t += $r; $d += $r.denominator }; is $t.raku, '949.5', 'Int accumulator turns Rat'; is $d, 113061, '.denominator of a body Rat' }
{ my $t = 0.5; for 1..2000 { $t = $t + 1/3 - 0.25 }; is $t.raku, '<1003/6>', 'a carried Rat across + and -' }
{ my $t = 0; for 1..2000 { $t -= 0.1 * $_ }; is $t.raku, '-200100.0', 'negative Rats' }
{ my $n = 0; for 1..2000 { my $r = 0.3 * $_; $n += $r.numerator - $r.denominator }; is $n, 3767700, '.numerator and .denominator' }
{ my $c = 0; for 1..2000 { my $r = 0.1 * ($_ % 13); $c++ if $r < 0.5; $c += 10 if $r == 0.3 }; is $c, 2309, 'Rat comparisons' }
{ my $t = 1.0; for 1..2000 { $t = $t * 1.5 if $_ < 120 }; is $t.WHAT.^name, 'Num', 'a denominator past 64 bits bails to the generic Num' }
{ my $t = 4611686018427380000.0; for 1..20000 { $t += 0.5 }; is $t.raku, '4611686018427390000.0', 'a numerator past 64 bits bails'; is $t.WHAT.^name, 'Rat', '... and stays a Rat' }
{ my $t = FatRat.new(0,1); for 1..2000 { $t += 0.25 }; is $t.WHAT.^name, 'FatRat', 'a FatRat stays a FatRat' }
{ my $t = 0; for 1..2000 { $t += 0.5 * $_; $t -= 0.5 * $_ }; is $t.WHAT.^name, 'Rat', 'zero sum stays a Rat' }
{ my $t = 0; for 1..2000 { $t += -0.75 * ($_ % 7) }; is $t.raku, '-4500.0', 'negative literal' }
{ my $t = 0; my $i = 0; while $i < 2000 { $t += 0.125; $i++ }; is $t.raku, '250.0', 'a while loop' }
{ my $t = 0; my $i = 0; for 1..2000 { $t += 0.5; $i++; last if $i == 1500 }; is $t, 750, '`last` leaves with the Rat written back' }
