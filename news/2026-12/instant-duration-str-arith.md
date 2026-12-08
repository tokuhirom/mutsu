# Instant and Duration keep their type with a Str operand

`Instant.from-posix($n) + ('0.' ~ $fraction)` (Net::OSC's
`time-stamp-to-instant`, declared `--> Instant`) answered a Rat: the
`Instant + Numeric` and `Duration + Numeric` arms of `+` and `-` only took an
operand that was already a number, and a Str fell through to plain numeric
addition. A Str or Bool beside an Instant or Duration is now numified first,
as rakudo does, and the result keeps its temporal type (#20562).
