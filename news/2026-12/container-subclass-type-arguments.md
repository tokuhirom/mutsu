# Type arguments of container subclasses, and `[*-1]` on a single item

A class that inherits `Array` or `Hash` now keeps and checks its type
arguments: `M[Int].new`, `my %h is M[Int]`, `my Int %h is M`, `M[Int]` as a
parameter type, `.of` and `.keyof`. A `constant` alias takes arguments too
(`constant K = Array; my K[Int] $x`). Wrong or surplus arguments are refused
with rakudo's messages.

A store such as `$x[*-1] = 6` or `%h[*-1] = ...` on a value that is one item
reaches the item or is out of range instead of creating a key, and
`"abc".NFC[*]`, `"/a/b".IO.parts[*]` and the `self.Str` of a method called as a
grammar rule answer what rakudo does (#23190).
