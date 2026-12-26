# The day of a `Date` can be counted from the end of the month everywhere

`Date.new(2024, 2, *)` was the last day of the month, but `Date.new(2024, 2, *-1)`,
`:day(*)`, the same forms of `DateTime.new` and `.clone(day => *-1)` died with
"Day out of range". A callable day now gets the number of days in the month, as
in rakudo.
