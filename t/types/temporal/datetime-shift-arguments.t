use Test;

# How .later and .earlier read their amount, and a DateTime as an operand.
plan 58;

my $day = Date.new(2024, 2, 29);
my $dt = DateTime.new(2024, 2, 29, 12, 30, 0);

# `earlier` negates its amount, which reads it as a number.
is $day.earlier(:months("2")), '2023-12-29', 'Date.earlier with an amount in a string';
is $day.earlier(:days("2")), '2024-02-27', '... of days';
is $day.earlier((:days("2"),)), '2024-02-27', '... in a list';
is $day.earlier(:days([1, 2])), '2024-02-27', '... a list is its count';
is (quietly $day.earlier(:days(Int))), '2024-02-29', '... a type object is 0';
throws-like { $day.earlier(:days("x")) }, X::Str::Numeric, '... text is refused';
throws-like { $day.later(:days("2")) }, Exception, 'Date.later takes no string';
throws-like { $day.later(:days(Int)) }, Exception, '... and no type object';
is $day.later(:days(<2>)), '2024-03-02', '... but an IntStr';
throws-like { $day.earlier(:hours(1)) }, Exception,
    message => "Cannot use '-1 hours' as a unit on a Date", 'the unit of a Date.earlier';

# Units are case-sensitive.
dies-ok { $day.later(:Day(1)) }, 'a Date has no unit Day';
is $dt.later(:Day(1)), $dt, 'a DateTime leaves an unknown unit alone';

# DateTime reads the amount as an Int.
is $dt.later(:days("2")), '2024-03-02T12:30:00Z', 'DateTime.later with a string';
is $dt.later(:hours("1.5")), '2024-02-29T13:30:00Z', '... which is truncated';
is $dt.later(:seconds("1.5")).second, 1.5, '... but not for seconds';
is $dt.earlier(:days("2")), '2024-02-27T12:30:00Z', 'DateTime.earlier with one';
dies-ok { $dt.later(:days("x")) }, 'an amount that is no number is refused';
dies-ok { $dt.later(:minutes("x")) }, '... of minutes';
dies-ok { $dt.later(:seconds("x")) }, '... of seconds';
throws-like { $dt.earlier(:days("x")) }, X::Str::Numeric, '... in .earlier';
throws-like { $dt.later(:hours(Int)) }, Exception, 'a type object is no amount';
throws-like { $dt.later(:years(Int)) }, Exception, '... of years';
is (quietly $dt.earlier(:hours(Int))), $dt, '... but 0 in .earlier';
dies-ok { $dt.later(:days(Inf)) }, 'an endless amount is refused';
dies-ok { $dt.later(:hours(Inf)) }, '... of hours';
throws-like { $dt.later(:seconds(Inf)) }, X::Numeric::CannotConvert, '... of seconds';
dies-ok { $dt.later(:days(2 ** 70)) }, 'an amount beyond a native int is refused';
dies-ok { $day.later(:days(2 ** 70)) }, '... for a Date';
is DateTime.new(0).later(:hours(10 ** 18)).hour, 16, 'a large amount of hours';
is $dt.later(:1441minutes), '2024-03-01T12:31:00Z', 'minutes past a day';
is $dt.earlier(:25hours), '2024-02-28T11:30:00Z', 'hours past a day';
is $dt.earlier(:31minutes), '2024-02-29T11:59:00Z', 'minutes past an hour';

# Arguments of other methods.
throws-like { $dt.in-timezone("x") }, X::Str::Numeric, '.in-timezone refuses text';
is $dt.in-timezone("60").offset, 60, '... and takes a number in a string';
dies-ok { $dt.in-timezone(Str) }, '... not the type Str';
dies-ok { $day.truncated-to(Str) }, '.truncated-to refuses a type object';
dies-ok { $day.truncated-to(3) }, '... and a number';
dies-ok { $day.yyyy-mm-dd(Str) }, '.yyyy-mm-dd refuses a type object';

# A DateTime beside an operator is the Num of its Instant.
my $zero = DateTime.new(0);
is-deeply $zero * 2, 20e0, 'DateTime * Int is a Num';
is-deeply $zero / 2, 5e0, 'DateTime / Int';
is-deeply $zero % 7, 3e0, 'DateTime % Int';
is-deeply $zero ** 2, 100e0, 'DateTime ** Int';
is-deeply -$zero, -10e0, '-DateTime';
is-deeply 1 - $zero, -9e0, 'Int - DateTime';
is-deeply "1" - $zero, -9e0, 'Str - DateTime';
is-deeply Date.new(1970, 1, 2) * $zero, 405880e0, 'Date * DateTime';
is-deeply Date.new(1970, 1, 2) - $zero, 40578e0, 'Date - DateTime';
is-deeply ([*] $zero, 2), 20e0, 'in a reduction';
{
    my $x = $zero;
    $x *= 2;
    is-deeply $x, 20e0, 'in an assignment';
}
is-deeply 1 - Instant.from-posix(0), -9e0, 'Int - Instant';
isa-ok Duration.new(5) - $zero, Duration, 'Duration - DateTime is a Duration';
is Duration.new(5) - Instant.from-posix(0), -5, '... and so is Duration - Instant';
throws-like { $zero + DateTime.new(1) }, Exception, message => /'has no meaning'/,
    'two DateTimes are not added';
throws-like { ($zero <=> "a").Str }, X::Str::Numeric, 'DateTime <=> text';
throws-like { ("a" <=> $zero).Str }, X::Str::Numeric, 'text <=> DateTime';
is $zero <=> 3, More, 'DateTime <=> Int';
is $zero <=> DateTime.new(1), Less, 'DateTime <=> DateTime';
ok +$zero ~~ 10, 'an Instant matches its number';
