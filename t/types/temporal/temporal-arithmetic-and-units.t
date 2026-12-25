use Test;

# Arithmetic on Date and Instant, and the units their methods refuse (#23906).

plan 14;

sub message(&code) { try { code().so }; $!.message }

my $d = Date.new(2020, 5, 5);
is $d + 1, Date.new(2020, 5, 6), 'Date + Int is a Date';
is $d + True, Date.new(2020, 5, 6), 'and + Bool';
is $d + 1.5, $d.daycount + 1.5, 'Date + Rat is a number of days';
is 1.5 + $d, $d.daycount + 1.5, 'the other way round';
is $d + 1e0, $d.daycount + 1, 'Date + Num';
is $d - Date.new(2020, 5, 1), 4, 'Date - Date';

like message({ now + now }), /Instant/, 'Instant + Instant is refused';
like message({ $d.later(hours => 1) }), /"Cannot use '1 hours' as a unit on a Date"/, 'a Date has no hours';
is message({ $d.later }), 'No time unit supplied', '.later without a unit';
is message({ DateTime.now.later }), 'No time unit supplied', 'of a DateTime';

is $d.truncated-to('weeks'), Date.new(2020, 5, 4), 'plural units truncate';
is DateTime.new(2020, 5, 5, 1, 2, 3).truncated-to('days'), DateTime.new(2020, 5, 5, 0, 0, 0), 'of a DateTime too';
dies-ok { $d.truncated-to('day') }, 'a Date cannot be truncated to a day';
dies-ok { $d.truncated-to('nonsense') }, 'nor to anything else';
