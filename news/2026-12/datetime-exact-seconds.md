# A DateTime keeps the exact second

`DateTime.new(594851817.182).second` is `57.182` again, not the nearest binary
float: a second is the number the DateTime was made with, and moments are
counted in whole nanoseconds. Leap seconds compare and convert as moments of
their own, `eqv` compares the moment rather than the time zone, `sort` and
`max` order Instants by time instead of by their text, `Duration + Duration`
and `Duration % Duration` stay Durations, and out-of-range seconds are refused
with Rakudo's messages (#23515).
