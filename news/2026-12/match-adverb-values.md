# A `:g` match assigned to a scalar stays a list, and :x and :nth take a Range from a variable

`my $m = "ab c" ~~ m:g/\w/` stored the number of matches. It now stores the
list of matches as one item, as Rakudo does, so `$m.elems`, `$m[1]` and
`$m.join` work. The same goes for `:ov`, `:ex` and `:x`.

`:x` and `:nth` also accept a Range, a List or an Array that is held in a
variable or a parameter: `"abcabc".match(/a|b/, :$x)` with `$x = 1..2` used to
die with "got invalid value of type Any for :x".
