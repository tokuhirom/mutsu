# A write through `$_` obeys the declared type of the variable

`my Int $s = 3; given $s { $_ = "x" }` stored the string without a word. The
assignment dies now with Rakudo's "Type check failed in assignment to $s", for
`given`, `with` and the statement modifier, and for an element of a typed
array or hash (`given @a[0]`).

Elements vivified through such an alias follow the same rule: `$_[0] = 1` in
`given $s`, `$s[0].push(1)` and an element of a sigilless parameter no longer
put an `Array` into a variable declared `Int`.

Four shapes that used to die or lose the write now work as in Rakudo:
`my Array[Int] $s; $s.push(1)`, `my Hash[Hash[Int]] $s; $s<a><b> = 1`,
`given $s<a> { $_ = 1 }` and `f($s<a>)` with an `is rw` parameter, the last two
for a variable that was still undefined.

A chained store checks its value against the element type of the container it
lands in: `my Array[Int] @a; @a[0][0] = 'x'` was accepted. A missing element
whose type takes no container refuses one at any depth
(`my Int %h; %h<a><b><c> = 1`).

`with %h<a> { $_ = 1 }` as the last statement of a block or routine writes the
element. It wrote to a copy, and `with %h<a> { f($_) }` passed one.
