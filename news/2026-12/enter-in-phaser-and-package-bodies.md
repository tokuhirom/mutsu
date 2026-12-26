# `ENTER` runs first in phaser, module, class and role bodies

An `ENTER` stands at the entry of the block it is written in, also when that
block is the body of another phaser or of a package:

```raku
module M { say 1; my $x = ENTER { say 2; 3 }; say $x }    # 2 1 3
BEGIN { say 1; ENTER say 2 }                              # 2 1
```

Both printed `1` first. In the same places:

- `LEAVE`, `KEEP` and `UNDO` of a module body run when the body ends, and its
  `PRE` and `POST` with the body, not while the module is declared.
- `ENTER { return-rw 4 }` in a routine is refused like `return`.
- A `CATCH` or `CONTROL` inside a phaser's block handles what that block throws
  (#23768).
