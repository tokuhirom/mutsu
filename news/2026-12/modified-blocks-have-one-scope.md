# `{ ... } if COND` has one scope, and runs in parentheses

- `OUTER::` inside a block with a statement modifier (`{ ... } if 1`, `for`, `with`, `while`) looked one scope too far, and `say $OUTER::d if 1` as the last statement of a routine, or under `with`, one scope too near. Both now name the scope Rakudo names.
- `({ 42 } if 1)` is 42: a parenthesised block with `if`, `unless`, `given`, `with`, `without` or `when` runs, as Rakudo 2026.11 does, instead of answering the Block.
