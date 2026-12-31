# Elements of native arrays and `abs` wrap at 64 bits

`-@a[0]` and `@a[0] + @a[0]` over a `my int @a`, the same with a sigilless name
of a native variable, and `abs($i)` of a native `int` are the machine
operations now, as in Rakudo. `@a[0] += @a[0]` no longer dies where the sum
leaves 64 bits. Beside a literal an element is still an `Int` (#25891).
