# A sigilless parameter of `while` is the value of the condition

`while @a -> \x { say x.raku }` prints `[1, 2]`; it printed `$[1, 2]`, and an assignment from `x` took one element. The same goes for `until` and `repeat`. `while $x -> \y { y = 0 }` writes `$x`, and so does the same body under `repeat`; it died with "Cannot modify an immutable Int". A `repeat` loop's sigilless parameter no longer overwrites an outer sigilless of the same name.
