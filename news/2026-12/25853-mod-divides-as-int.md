# `mod` of numbers that are no `Int`s divides as `div` does

`$a mod $b` is `$a - ($a div $b) * $b`, and `div` takes both sides as `Int`s:
`7.9 mod 2.9` is -0.8, not 2.1, and `7.9 mod 0.5` and `0.1e0 mod "0.1"` divide
by zero, as in Rakudo. Text and `Duration`s follow the same rule. `%` keeps the
floored remainder (#25853).
