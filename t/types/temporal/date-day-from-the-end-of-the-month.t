use v6;
use Test;

# A day of `*` is the last one of the month, and a callable day gets the number
# of days in the month: `*-1` is the last day but one.

plan 20;

is Date.new(2024, 2, *), '2024-02-29', '* is the last day';
is Date.new(2024, 2, *-1), '2024-02-28', '*-1 is the one before';
is Date.new(2023, 2, * - 5), '2023-02-23', 'of a year that is no leap year';
is Date.new(2024, 2, { $_ div 2 }), '2024-02-14', 'any block will do';
sub third-last($days) { $days - 2 }
is Date.new(2024, 4, &third-last), '2024-04-28', 'and any routine';

is Date.new(:year(2024), :month(2), :day(*)), '2024-02-29', 'named *';
is Date.new(:day(*-1), :month(2), :year(2024)), '2024-02-28', 'named *-1, in any order';
is Date.new(:year(2024), :day(*)), '2024-01-31', 'the month defaults to January';

is DateTime.new(2024, 2, *, 1, 2, 3), '2024-02-29T01:02:03Z', 'DateTime with *';
is DateTime.new(2024, 2, *-1, 1, 2, 3), '2024-02-28T01:02:03Z', 'DateTime with *-1';
is DateTime.new(:year(2024), :month(2), :day(*-1), :hour(5)), '2024-02-28T05:00:00Z',
    'DateTime with a named *-1';

my $date = Date.new('2024-02-10');
is $date.clone(day => *), '2024-02-29', 'clone to the last day';
is $date.clone(day => *-1, month => 4), '2024-04-29', 'clone counts in the new month';
is $date.clone(year => 2023, day => *-1), '2023-02-27', 'and in the new year';
is DateTime.new('2024-02-10T00:00:00Z').clone(day => *), '2024-02-29T00:00:00Z',
    'DateTime.clone';

class Dated is Date { has $.note }
my $dated = Dated.new(2024, 2, *-1, :note<x>);
is-deeply ($dated.^name, $dated.day, $dated.note), ('Dated', 28, 'x'), 'a subclass';

throws-like { Date.new(2024, 2, * + 1) }, X::OutOfRange,
    message => 'Day out of range. Is: 30, should be in 1..29', 'past the end';
throws-like { Date.new(2024, 2, { 0 }) }, X::OutOfRange, 'before the start';
throws-like { Date.new(2024, 2, *.Str) }, X::TypeCheck::Return, 'the day has to be an Int';
throws-like { Date.new(2024, 2, { die 'boo' }) }, X::AdHoc, message => 'boo',
    'the exception of the callable gets out';
