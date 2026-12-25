use Test;

# A `Date` in arithmetic is its day count (#24048). It was its POSIX seconds
# except beside a plain Int, and an object that merely had a `year`, a `month`
# and a `day` was taken for a `Date`.

plan 82;

my $d = Date.new("2026-01-31");
my $t = DateTime.new("2026-01-31T00:00:00Z");
my $i = $t.Instant;
my $five = Duration.new(5);

# A number that is no Int leaves the Date
is-deeply $d + 1.5, 61072.5, 'Date + Rat';
is-deeply 1.5 + $d, 61072.5, 'Rat + Date';
is-deeply $d - 1.5, 61069.5, 'Date - Rat';
is-deeply $d + 1e0, 61072e0, 'Date + Num';
is-deeply $d + "1", 61072, 'Date + Str is a number';
is-deeply $d - "1", 61070, 'Date - Str is a number';
is-deeply $d + 1i, 61071+1i, 'Date + Complex';
is-deeply 5 - $d, -61066, 'Int - Date';
is-deeply $d % 7, 3, 'Date % Int';
is-deeply $d * 2, 122142, 'Date * Int';
is-deeply $d + $d, 122142, 'Date + Date';
is-deeply $d + (1, 2), 61073, 'Date + a list, which is its length';
is-deeply ($d >>+>> 1.5), 61072.5, 'hyper';
is-deeply ($d,).map(* + 1.5).head, 61072.5, 'WhateverCode';
is-deeply ([+] $d, 1.5), 61072.5, 'reduction';
{
    my $e = $d;
    $e += 1.5;
    is-deeply $e, 61072.5, '+=';
}

# What is an Int moves it by days
is $d + 1, "2026-02-01", 'Date + Int';
isa-ok $d + 1, Date;
is $d + True, "2026-02-01", 'Date + Bool';
is $d - True, "2026-01-30", 'Date - Bool';
is $d + <1>, "2026-02-01", 'Date + IntStr';
is <1> + $d, "2026-02-01", 'IntStr + Date';
is $d - <1>, "2026-01-30", 'Date - IntStr';
is-deeply $d - Date.new("2026-01-01"), 30, 'Date - Date';

# Beside a Duration, an Instant and a DateTime
is $d + $five, 61076, 'Date + Duration';
is $d - $five, 61066, 'Date - Duration';
is ($i - $d).tai, $i.tai - 61071, 'Instant - Date';
isa-ok $i - $d, Instant;
isa-ok $t - $d, Instant;
is $d - $t, 61071 - $i.tai, 'Date - DateTime';
isa-ok $t + "1", Instant;
isa-ok $t + True, Instant;
is $t + True, $i + 1, 'DateTime + Bool';
isa-ok $t + $five, DateTime;
isa-ok $t - $t, Duration;

# No number at all
dies-ok { my $x = $d + "abc"; $x.sink; ~$x }, 'Date + a string that is no number';
dies-ok { my $x = $d - "abc"; $x.sink; ~$x }, 'Date - a string that is no number';
dies-ok { my $x = $i + "abc"; $x.sink; ~$x }, 'Instant + a string that is no number';

# Comparison
ok $d ~~ 61071, 'Date ~~ Int';
ok $t ~~ $i.tai, 'DateTime ~~ number';
ok $t == $i.tai, 'DateTime == number';
nok $t != $i.tai, 'DateTime != number';
is-deeply $t <=> 5, More, 'DateTime <=> number';
is-deeply $d <=> $t, Less, 'Date <=> DateTime';
is-deeply $d cmp $t, Less, 'Date cmp DateTime compares strings';
is-deeply $d cmp 5, Less, 'Date cmp Int compares strings';
is-deeply 5 cmp $d, More, 'Int cmp Date compares strings';

# Subclasses, however made, and mixins
class Day is Date {
    method first-of($year) { self.bless(:$year, :month(1), :day(1)) }
}
is-deeply Day.new("2026-01-31") + 1.5, 61072.5, 'a subclass of Date';
isa-ok Day.new("2026-01-31") + 1, Day;
is Day.first-of(2020) + 1, "2020-01-02", 'made with bless';
is-deeply ($d but role { }) + 1.5, 61072.5, 'a Date with a role';

# An object that only looks like one
class Period {
    has $.year; has $.month; has $.day; has $.days; has $.note;
    method Numeric { 7 }
}
my $p = Period.new(:2026year, :1month, :2day, :3days, :note<a>);
is $p + 1, 8, 'an object with a year and days adds its Numeric';
is $p - 1, 6, 'and subtracts it';
like ~$p, /^ 'Period<'/, 'its string is an object\'s';
nok $p eqv Period.new(:2026year, :1month, :2day, :3days, :note<b>), 'its eqv sees every attribute';
class Moment {
    has $.year; has $.month; has $.day; has $.hour; has $.minute; has $.second; has $.timezone;
    has $.note;
    method Numeric { 7 }
}
sub moment($note) { Moment.new(:1year, :1month, :1day, :1hour, :1minute, :1second, :0timezone, :$note) }
is moment("a") + 1, 8, 'an object with the attributes of a DateTime';
is moment("a") - moment("a"), 0, 'two of them';
like ~moment("a"), /^ 'Moment<'/, 'its string';
nok moment("a") eqv moment("b"), 'its eqv';

# Texts found on the way
throws-like { $d.truncated-to("foo") }, Exception, message => "Cannot truncate Date object to 'foo'";
throws-like { $t.truncated-to("foo") }, Exception, message => "Cannot truncate DateTime object to 'foo'";
throws-like { (1+2i) < 1 }, X::Numeric::Real, message => "Cannot convert 1+2i to Real: imaginary part not zero";
throws-like { (1+2i) <=> 1 }, X::Numeric::Real, message => "Cannot convert Complex to Real: Complex is not numerically orderable";
throws-like { 1 <=> "a" }, X::Str::Numeric, message => /"base-10 number must begin with valid digits"/;
isa-ok ~^"a", Failure;

# The routines that go through `.Numeric`
is-deeply abs($d), 61071, 'abs(Date)';
is-deeply floor($d), 61071, 'floor(Date)';
is-deeply round($d, 10), 61070, 'round(Date, Int)';
is-deeply round($t), $i.tai.Int, 'round(DateTime)';
is-deeply round(set(1, 2)), 2, 'round(Set)';

# A subclass keeps its own attributes
class Noted is Date { has $.note = "a" }
class NotedTime is DateTime { has $.note = "a" }
is Noted.new("2026-01-31").clone(:note<b>).note, "b", 'Date.clone overrides one';
is NotedTime.new("2026-01-31T00:00:00Z").clone(:note<b>).note, "b", 'and DateTime.clone';
is Noted.new("2026-01-31", :note<c>).succ.note, "c", 'succ keeps them';

# An operand a closure returned (Cro::HTTP's session store).
{
    my $moment = Instant.from-posix(10);
    my $length = Duration.new(3);
    my $day = Date.new(2024, 1, 1);
    my &moment = { $moment };
    my &length = { $length };
    my &day = { $day };
    isa-ok moment() + $length, Instant, 'an Instant out of a closure plus a Duration';
    isa-ok $length + moment(), Instant, 'on the right';
    isa-ok moment() - length(), Instant, 'minus';
    isa-ok moment() - moment(), Duration, 'two of them';
    isa-ok length() + length(), Duration, 'two Durations';
    isa-ok length() % 2, Duration, '% of one';
    isa-ok -length(), Duration, 'prefix -';
    is day() + 1, '2024-01-02', 'a Date';
    is day() - day(), 0, 'two Dates';
}
