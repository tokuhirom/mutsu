use Test;

# The second of a DateTime is the number it was made with, and moments are
# counted in whole nanoseconds: no binary float in between (#23515).

plan 78;

# ---- the second ----

is DateTime.new(594851817.182).second, 57.182, 'a Rat epoch keeps its fraction';
isa-ok DateTime.new(594851817.182).second, Rat, '... as a Rat';
is DateTime.new(441763200.000001).second, 0.000001, 'a millionth of a second';
is DateTime.new(2000, 1, 1, 0, 0, <1/3>).second, <1/3>, 'a third of a second';
isa-ok DateTime.new(2000, 1, 1, 0, 0, 1.5e0).second, Num, 'a Num second stays a Num';
isa-ok DateTime.new(2000, 1, 1, 0, 0, 1).second, Int, 'an Int second stays an Int';
is DateTime.new('2000-01-01T00:00:05.50Z').second, 5.5, 'the second of a string';
is DateTime.new('2000-01-01T00:00:05,25Z').second, 5.25, '... after a comma';
isa-ok DateTime.new('2000-01-01T00:00:05Z').second, Int, 'a whole second of a string is an Int';
throws-like { DateTime.new('2000-01-01T00:00:05.1234567890123Z') },
    X::Temporal::InvalidFormat, 'thirteen digits after the point are too many';
is DateTime.new(2000, 1, 1, 0, 0, 1).clone(second => 2.5).second, 2.5, 'clone(:second)';
is DateTime.new(2000, 1, 1, 0, 0, 1.5e0).in-timezone(3600).second.raku, '1.5e0',
    'in-timezone keeps the second';
is DateTime.new(2000, 1, 1, 0, 0, 1.5).truncated-to('second').second.raku, '1',
    'truncated-to makes it whole';
is DateTime.new(2000, 1, 1, 0, 0, <1/3>).Str, '2000-01-01T00:00:00.333333Z',
    'six digits are written';
is DateTime.new(2000, 1, 1, 0, 0, <1/3>).raku, 'DateTime.new(2000,1,1,0,0,0.333333)',
    '... by .raku too';

# ---- posix, day fraction ----

is DateTime.new(728275515.768).posix(:real), 728275515.768, 'posix(:real) is exact';
is DateTime.new(1969, 12, 31, 23, 59, 59.5).posix(:real), -0.5, '... before 1970';
is DateTime.new(1969, 12, 31, 23, 59, 59.5).posix, -1, 'posix counts whole seconds';
is DateTime.new(2000, 1, 1, 0, 0, <1/3>).posix(:real), <2840054401/3>, '... of a third';
is DateTime.new(2000, 1, 1, 0, 0, 1.5).day-fraction, <1/57600>, 'day-fraction is exact';
isa-ok DateTime.new(2000, 1, 1, 0, 0, 1.5e0).day-fraction, Num, '... a Num for a Num second';
isa-ok DateTime.new(2000, 1, 1, 0, 0, 1.5e0).julian-date, Num, 'as is the julian-date';

# ---- arithmetic ----

is DateTime.new(2429192650) - DateTime.new(1127194057.453), 1301998597.547,
    'the difference of two DateTimes';
is (DateTime.new(1448000000) + Duration.new(0.987654321)).second, 20.987654321,
    'DateTime + Duration keeps nanoseconds';
is (DateTime.new(1448000000) - Duration.new(0.987654321)).second, 19.012345679,
    'DateTime - Duration too';
is DateTime.new(2000, 1, 1, 0, 0, 0).later(seconds => 0.1).second, 0.1, 'later(:seconds)';
is (DateTime.new(2000, 1, 1, 0, 0, 5) + 1.25).raku, 'Instant.from-posix(946684806.25)',
    'DateTime + Real is an Instant';
is (DateTime.new(2000, 1, 1, 0, 0, 5) - 1.25).raku, 'Instant.from-posix(946684803.75)',
    'DateTime - Real too';
is (Duration.new(125.94) mod 7).raku, 'Duration.new(6.94)', 'Duration mod Real';
is (Duration.new(-1.5) mod 4).raku, 'Duration.new(2.5)', '... of a negative one';
is (-Duration.new(5)).raku, 'Duration.new(-5.0)', '-Duration is a Duration';
lives-ok { DateTime.new(2000, 1, 1, 0, 0, 0) < DateTime.new(2000, 1, 1, 0, 0, <1/3>) },
    'seconds of different types are compared';

# ---- leap seconds ----

my $leap = DateTime.new('1972-06-30T23:59:60Z');
my $next = DateTime.new('1972-07-01T00:00:00Z');
ok $leap < $next, 'a leap second is before the next midnight';
nok $leap == $next, '... and not equal to it';
nok $leap ~~ $next, '... nor accepted by it';
ok $leap > DateTime.new('1972-06-30T23:59:59Z'), '... and after 23:59:59';
is $next - $leap, 1, 'they are a second apart';
is $leap.Instant.raku, 'Instant.from-posix(78796800.0,True)', '.raku names the leap second';
is-deeply $leap.Instant.to-posix.List, (78796800.0, True), 'to-posix too';
is $leap.Instant.DateTime, $leap, 'and back';
is DateTime.new('1972-06-30T23:59:60.5Z').in-timezone(3600).second, 60.5,
    'a leap second in another zone';
is DateTime.new('1972-06-30T23:59:60.5Z').later(:1second).second, 0.5, 'one second later';

# ---- Instant, years, refusals ----

is Instant.from-posix(946684801.123456789).raku, 'Instant.from-posix(946684801.123456789)',
    'Instant.raku is exact';
is-deeply Instant.from-posix(1.25).to-posix.List, (1.25, False), 'to-posix gives a Rat';
is ~DateTime.new(-1, 1, 1, 0, 0, 0), '-0001-01-01T00:00:00Z', 'a negative year has four digits';
for -0.5, 61.5 -> $second {
    throws-like { DateTime.new(2000, 1, 1, 0, 0, $second) }, X::OutOfRange,
        "a second of $second is out of range", message => /'should be in ^61'/;
}
throws-like { DateTime.new(2000, 1, 1, 0, 0, 60) }, X::OutOfRange,
    'a leap second at midnight', message => /'a leap second can occur only at 23:59'/;
throws-like { DateTime.new(2000, 1, 1, 23, 59, 60) }, X::OutOfRange,
    'a leap second on a day without one', message => /'There is no leap second on UTC 2000-01-01'/;

# ---- order, equality and Duration arithmetic ----

my @moments = Instant.from-posix(10), Instant.from-posix(9), Instant.from-posix(100);
is-deeply @moments.sort.map(*.to-posix[0]).List, (9.0, 10.0, 100.0), 'Instants sort by moment, not by text';
is @moments.max.to-posix[0], 100, 'max of Instants';
is @moments.min.to-posix[0], 9, 'min of Instants';
is (Duration.new(10), Duration.new(9)).max, 10, 'max of Durations';
isa-ok Duration.new(1) + Duration.new(2), Duration, 'Duration + Duration';
isa-ok Duration.new(7) % Duration.new(4), Duration, 'Duration % Duration';
is Duration.new(7) % Duration.new(4), 3, '... has the rest';
my $utc = DateTime.new('2000-01-01T12:00:00Z');
ok $utc eqv $utc.in-timezone(3600), 'the same moment in two zones is eqv';
nok $utc eqv $utc.later(:1second), '... another moment is not';
is DateTime.new(<1.5>).second, 1.5, 'an allomorph as an epoch';
is ~DateTime.new(2**70), '+37411459154216-09-30T16:17:04Z', 'an epoch above 64 bits';
is ~DateTime.new(127317232781632218937129), '+4034522497029953-07-13T17:38:49Z', '... and a larger one';

# ---- the shape of a date or a timestamp ----

for <2010-1-2 2010-01-2 10-01-02 2010-01-002 2010-01> -> $text {
    throws-like { Date.new($text) }, X::Temporal::InvalidFormat, "Date: $text";
}
for <2012-12-22T7:02:00 2012-12-22T07:2:00 2012-12-22T07:02:0 2012-12-22T07:02
     2012-1-22T07:02:00 2012-12-22T07:02:00+0 2012-12-22T07:02:00+00:
     2012-12-22T07:02:00+000 2012-12-22T07:02:00+00:000> -> $text {
    throws-like { DateTime.new($text) }, X::Temporal::InvalidFormat, "DateTime: $text";
}
is DateTime.new('2012-12-22T07:02:00+09').offset, 32400, 'a zone of hours only';
is DateTime.new('2012-12-22T07:02:00-0930').offset, -34200, 'a zone without a colon';
is Date.new('٢٠١٠-01-02'), Date.new(2010, 1, 2), 'digits of another script';
