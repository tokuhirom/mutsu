use Test;

# `**` with a Num base and an Int or Num exponent answers through the shared
# power routine directly; these pin that path's answers, and that a junction
# exponent or a user `infix:<**>` still take theirs.

plan 12;

is 1.5e0 ** 2, 2.25e0, 'Num ** Int';
isa-ok 1.5e0 ** 2, Num, 'Num ** Int is a Num';
is 2e0 ** -2, 0.25e0, 'Num ** negative Int';
is 4e0 ** 0.5e0, 2e0, 'Num ** Num';
is 0e0 ** 0, 1e0, '0e0 ** 0';
ok (NaN ** 2).isNaN, 'NaN ** Int';
is NaN ** 0, 1e0, 'NaN ** 0';
ok ((-8e0) ** (1/3).Num).isNaN, 'negative Num ** fractional Num';
ok (2e0 ** (1|2)) == 4e0, 'a junction exponent autothreads';
is-deeply 2e0 ** 1e400, Inf, 'Num ** Inf';

my $s = 0e0;
for ^50 -> $i { $s += ($i * 1e0) ** 2 }
is $s, 40425e0, 'a loop of Num ** Int';

{
    sub infix:<**>(Num $a, Int $b) { "user $a $b" }
    is 1.5e0 ** 2, 'user 1.5 2', 'a user infix:<**> still wins';
}
