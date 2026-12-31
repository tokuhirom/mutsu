# `Pair.new` and `List.new` keep the type of a variable

A Pair made by `Pair.new('k', $x)` holds the container of `$x`, but forgot its
type: `my Int $x; Pair.new('k', $x).value = 'a'` was accepted. It is refused
now, as it is for `k => $x`. The same holds for an element of `List.new($x)`.
