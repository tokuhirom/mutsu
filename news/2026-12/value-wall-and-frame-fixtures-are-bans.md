# `check-value-wall` and `check-frame-fixtures` are bans

Both guards compared a count with a recorded number. Now any match fails and
the message names the line:

- `check-value-wall`: a direct `Value::<Variant>` outside the representation
  module. The count had reached 0; `scripts/value-wall-baseline.txt` is gone.
- `check-frame-fixtures`: an `Env` read or write under `self`, `?CLASS` or
  `?ROLE`. It counted every mention of the names, harmless comparisons too;
  those no longer count, and `scripts/frame-fixtures.d/` is gone. An access that
  is right says why in a `// frame-fixtures: allow -- <reason>` comment.

A role's `BUILD`/`TWEAK` run by a mixin put `self` into the environment, the one
such write left. It reads the frame record now.
