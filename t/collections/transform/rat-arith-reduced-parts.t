use Test;

# `+ - * /` on a plain Rat/Int pair compute the reduced result directly from
# operands in lowest terms (#19312). Every result must equal the one exact
# FatRat arithmetic gives, in lowest terms with a positive denominator, and
# results that overflow a machine Rat keep their old (BigRat / Num) answers.

my @vals = 0, 1, -1, 7, -12, 1/2, -1/2, 2/3, -5/6, 7/12, 3/4, -9/10, 355/113,
    1/9223372036854775807, 9223372036854775806/9223372036854775807;
my @ops = (
    '+', { $^a + $^b }, { $^a.FatRat + $^b.FatRat },
    '-', { $^a - $^b }, { $^a.FatRat - $^b.FatRat },
    '*', { $^a * $^b }, { $^a.FatRat * $^b.FatRat },
    '/', { $^a / $^b }, { $^a.FatRat / $^b.FatRat },
);

my $checked = 0;
my @bad;
for @ops -> $name, &op, &exact {
    for @vals X @vals -> ($a, $b) {
        next if $name eq '/' && $b == 0;
        my $got = op($a, $b);
        my $want = exact($a, $b);
        $checked++;
        if $got ~~ Rat {
            my ($n, $d) = $got.nude;
            @bad.push("$a $name $b: {$got.raku} vs {$want.raku}")
                unless $n == $want.numerator && $d == $want.denominator;
        }
        else {
            # Num degradation or an Int quotient: compare the value.
            @bad.push("$a $name $b: {$got.raku} vs {$want.raku}")
                unless $got == $want || abs($got - $want) <= 1e-15 * abs($want);
        }
    }
}

plan 6;
ok $checked > 800, "checked $checked operand pairs";
is @bad.elems, 0, 'every result equals the exact one in lowest terms';
diag $_ for @bad.head(10);

is-deeply (1/2 + 1/2), 1.0, '1/2 + 1/2 is 1.0';
is (1/6 - 1/6).nude, (0, 1), 'a zero difference is 0/1';
is ((-3/4) / (-9/8)).nude, (2, 3), 'dividing by a negative moves its sign';
is (2/3 * 0).nude, (0, 1), 'a zero product is 0/1';
