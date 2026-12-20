use Test;
use NativeCall;

# A native routine called many times resolves its library and symbol once
# per routine; two routines bound to different symbols of the same library,
# and two routines bound to the same symbol, each keep their own entry.
# Expected values are the `raku` output.

plan 7;

sub c-abs(int32 --> int32) is native is symbol('abs') {*}
sub c-labs(long --> long) is native is symbol('labs') {*}
sub other-abs(int32 --> int32) is native is symbol('abs') {*}
sub c-strlen(Str --> size_t) is native is symbol('strlen') {*}

my $sum = 0;
$sum += c-abs(-$_) for ^200;
is $sum, 19900, 'abs called 200 times';

$sum = 0;
$sum += c-labs(-$_ * 3) for ^100;
is $sum, 14850, 'labs called 100 times';

is other-abs(-7), 7, 'a second routine on the same symbol';
is c-abs(-8), 8, 'the first routine still calls abs';

my @lens = <a bb ccc dddd>.map({ c-strlen($_) });
is @lens.join(','), '1,2,3,4', 'strlen on several strings';
is c-strlen(''), 0, 'strlen of the empty string';

sub missing(--> int32) is native is symbol('mutsu_no_such_symbol_22924') {*}
throws-like { missing() }, Exception, 'a missing symbol still throws';
