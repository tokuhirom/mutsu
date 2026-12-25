# Built-ins read a count or a position from an object

An object given where a built-in reads a number was ignored, or the call died with "No such method". It is now read with its own coercion methods, as in rakudo: `"abc".substr($obj)` calls `$obj.Int`, `(1..5).head($obj)` calls `$obj.Real`, `$obj.Numeric` and `$obj.Int`. This covers `substr`, `substr-rw`, `chop`, `indent`, `skip`, `head`, `tail`, `words`, `lines`, `rotor`, `pick`, `roll`, `combinations`, `polymod`, `round`, `AT-POS`, `ASSIGN-POS`, the limits of `comb` and `split`, and every `[ ]` subscript: slices, ranges, stores, `:delete` and several dimensions (#24272).

`index`, `rindex`, `contains`, `indices`, `rotate`, `comb` and `split` refuse an object that is no `Cool` where they took it for a number or an empty match.

A user's own `multi postcircumfix:<[ ]>(@a, Key $k)` or `postcircumfix:<{ }>(%h, Key $k)` is now asked before the object is read as a number or a key.

`$s.substr-rw("1", "1") = "X"` replaces one character, not the rest of the string.
