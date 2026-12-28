# Decimal numbers of more than 38 digits: read from a string, and asked for
# their type once they are values.
use Test;
use nqp;

plan 32;

my $table = '0.17267316464601142810085377187657082221539595880229';
my $value = $table.Numeric;
isa-ok $value, Rat, 'a 50-digit fraction is a Rat';
is $value.numerator, 17267316464601142810085377187657082221539595880229, 'its numerator';
is $value.denominator, 10 ** 50, 'its denominator';
is $value.nude.join('/'), $table.Rat.nude.join('/'), '.Rat agrees';
is-deeply +$table, $value, 'prefix + agrees';
isa-ok $table + 0, Num, 'infix + gives up a denominator that long';
is-deeply "-$table".Numeric, -$value, 'a negative one';
is ('  ' ~ $table ~ "\n").Numeric, $value, 'white space around it is skipped';

# Lowest terms.
is ('0.5' ~ '0' x 60).Numeric.nude.join('/'), '1/2', 'trailing zeros are cancelled';
is ('0.' ~ '0' x 70).Numeric.nude.join('/'), '0/1', 'a long zero';
is ('3.' ~ '0' x 45).Numeric.nude.join('/'), '3/1', 'a long whole number';
isa-ok ('3.' ~ '0' x 45).Numeric, Rat, 'which is still a Rat';
is ('0.' ~ (5 ** 80).fmt('%090d')).Numeric.nude.join('/'), "1/{2 ** 90 * 5 ** 10}", 'only fives to cancel';
is ('0.' ~ (2 ** 100).fmt('%090d')).Numeric.nude.join('/'), "{2 ** 10}/{5 ** 90}", 'only twos to cancel';
is ('1.' ~ '0' x 39 ~ '25').Numeric.nude.join('/'), "{4 * 10 ** 39 + 1}/{4 * 10 ** 39}", 'some of each';

# Whole numbers, and texts that are no number.
is ('9' x 39).Numeric, 10 ** 39 - 1, 'a whole number of 39 digits';
isa-ok ('9' x 39).Numeric, Int, 'which is an Int';
is ('-' ~ '9' x 60).Numeric, 1 - 10 ** 60, 'a negative one of 60 digits';
isa-ok ("$table" ~ 'x').Numeric, Failure, 'a letter after it is a Failure';
isa-ok ($table ~ '.1').Numeric, Failure, 'and so is a second point';
is ($table ~ 'e0').Numeric.^name, 'Num', 'an exponent makes a Num';

# The type of such a value, asked twice: the second answer may be a remembered one.
my $fat = FatRat.new(10 ** 50 + 1, 10 ** 49);
for 1, 2 -> $time {
    is nqp::istype($value, Rat), 1, "a big Rat is a Rat ($time)";
    is nqp::istype($value, FatRat), 0, "and no FatRat ($time)";
    is nqp::istype($fat, FatRat), 1, "a big FatRat is a FatRat ($time)";
    is nqp::istype($fat, Rat), 0, "and no Rat ($time)";
}
sub kind($v) { do given $v { when FatRat { 'FatRat' }; when Rat { 'Rat' }; default { 'other' } } }
is ($value, $fat, 1.5, 1.5.FatRat, $value, $fat).map(&kind).join(' '), 'Rat FatRat Rat FatRat Rat FatRat',
    'given/when tells the two apart';
multi sub which-one(Rat $) { 'Rat' }
multi sub which-one(FatRat $) { 'FatRat' }
is ($value, $fat, 1.5, $fat, $value).map({ which-one($_) }).join(' '), 'Rat FatRat Rat FatRat Rat',
    'and so does a multi';
is [$value, $fat].map({ .WHAT.raku }).join(' '), 'Rat FatRat', '.WHAT';
