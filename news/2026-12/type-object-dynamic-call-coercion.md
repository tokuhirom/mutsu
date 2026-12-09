# `$x.&(Type)` coerces, and a stored `Array[Int]` is callable

An unquoted dynamic call `$x.&(Type)` / `$x.$type` treated a type object as a
method *name*, so `$list.&(Array[Int])` died with "No such method
'Array[Int]'". `.&(Int)` only seemed to work because `.Int` happens to be a
method too. The type object is now invoked on the receiver, a coercion
(`Array[Int]($list)`), as in rakudo.

Invoking a parameterized aggregate type held in a variable
(`my $t = Array[Int]; $t(...)`) also failed, with "Unknown function:
Array[Int]". It now builds the typed aggregate, as the literal
`Array[Int](...)` does.

OEIS's `t/02-attributes.t` compares against `$seq[^n].&(Array[Int])`
(REA-only sweep, #20342).
