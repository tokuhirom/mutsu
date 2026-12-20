use Test;

# A Num compared with an Int compares as two Nums; arithmetic with a Num
# operand yields a Num even under `$*RAT-OVERFLOW = FatRat`.

plan 18;

ok 3 == 3e0, 'Int == Num';
ok 3e0 == 3, 'Num == Int';
nok 3 == 3.5e0, 'Int == Num, unequal';
ok 2 < 2.5e0, 'Int < Num';
ok 2.5e0 > 2, 'Num > Int';
ok 2e0 <= 2, 'Num <= Int';
ok 2 >= 2e0, 'Int >= Num';
nok 2 > 2e0, 'Int > Num, equal';
ok 9007199254740993 == 9007199254740992e0, 'a large Int compares through its Num value';
nok 9007199254740993 > 9007199254740992e0, 'and is not greater';
nok NaN == 0, 'NaN == Int';
nok 0 < NaN, 'Int < NaN';
ok Inf > 5, 'Inf > Int';
ok -Inf < -5, '-Inf < Int';
ok -0e0 == 0, '-0e0 == 0';
ok 3 != 3.5e0, 'Int != Num';

{
    my $*RAT-OVERFLOW = FatRat;
    isa-ok 1.5 * 2e0, Num, 'Rat * Num is a Num under FatRat overflow';
    isa-ok 2e0 + 0.5, Num, 'Num + Rat is a Num under FatRat overflow';
}
