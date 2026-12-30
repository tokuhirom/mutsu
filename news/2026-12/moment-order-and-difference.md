# Comparing and subtracting dates and times is faster, and exact

`<`, `<=`, `>`, `>=`, `==`, `!=` and `<=>` on two `Date`s, `DateTime`s, `Instant`s or `Duration`s read the fields directly, and so do `+` and `-`. Two `Instant`s or `DateTime`s that differ only by nanoseconds far from the epoch are no longer equal.
