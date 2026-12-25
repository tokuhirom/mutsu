# More programs are refused before they run

Rakudo refuses these at compile time; mutsu ran them, or failed only when the code was reached (#24325).

- `say $x if my $x = 5` (and `with`, `for`, `given`, `while`, `unless`): the statement stands before the declaration in its modifier, so `$x` is not declared there.
- Parameters in an impossible order (`for 1 -> $a?, $b { }`, `if 1 -> :$a, $x { }`) and repeated ones (`-> $x, $x { }`) in the block of any statement. A variable an unpacked parameter declares counts too: `sub f($a, ($a, $b)) { }`.
- `loop { $^a }`: the block of a `loop` takes no signature.
- A call that can never bind to a routine without a written signature: `sub f { $:a }; f`, `sub f { $^a }; f`, `sub f { }; f 1`.

`sub f { $^a }; f($x, $x)` silently dropped the second argument; it is now "Too many positionals passed", which also comes ahead of a missing named argument.
