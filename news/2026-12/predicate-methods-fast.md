# Small predicate methods are much cheaper to call

A method whose body is a short test on the object's attributes is now about
four times cheaper to call. Examples are `!$!text.defined`, `$!n == 0`,
`$!a && $!b`, `$!n == 0 || $!m > 3` and `$!n > 0 ?? $!n !! -$!n`.

Such a body is now evaluated directly, without setting up a call frame. That
works when its values are plain numbers, strings, Bools or unset built-in
attributes. Any other value, such as a Rat, an object or a string compared
with `==`, runs the method the ordinary way. The results are the same.

| body | before | after (instructions per call) |
|---|---|---|
| `!$!text.defined` | 8,900 | 1,900 |
| `$!n == 0` | 6,200 | 1,850 |
| `$!t.defined && $!t ne "0" && $!t ne ""` | 13,000 | 3,300 |
| `$!n > 0 ?? $!n !! -$!n` | 10,100 | 2,400 |

A body that compared with a string literal spelled like a match variable,
such as `"0"` or `"/"`, also took the slowest call path. That no longer
happens. Text::CSV's `getline` costs about 6% fewer instructions per row.
