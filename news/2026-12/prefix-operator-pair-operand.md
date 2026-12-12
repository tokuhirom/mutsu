# A user prefix operator receives a colonpair operand as a Pair

An operator's operand is data, never a named argument. `sub prefix:<s>($p)` applied as `s:foo` must receive the Pair `:foo`, but mutsu parsed the operand like a listop argument, so the colonpair became a named argument and the call died with "Too few positionals". The operand is now marked positional, as a circumfix operand already was.

Symbol creates its symbols with `s:name`. Its `t/basic.t` now passes, as on rakudo (#21251).
