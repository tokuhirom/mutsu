use Test;

# `self.bless(year => $y, ...)` in a Date or DateTime subclass takes the
# fields from variables as it does from literals: they used to be ignored and
# the date read as 1970-01-01 (Date::Calendars' GregorianDate). Expected
# answers are rakudo 2026.11's.

plan 5;

class D is Date {
    method new(:$y) { self.bless(year => $y, month => 2, day => 3) }
}
my $d = D.new(y => 2010);
is $d.year, 2010, 'the year from a variable';
is $d.month, 2, 'the month';
is $d.daycount, 55230, 'the daycount';
is ~$d, '2010-02-03', 'the Str';

class T is DateTime { }
my $h = 5;
is T.bless(year => 2001, month => 1, day => 1, hour => $h, minute => 0, second => 0, timezone => 0).hour,
    5, 'a DateTime subclass field from a variable';
