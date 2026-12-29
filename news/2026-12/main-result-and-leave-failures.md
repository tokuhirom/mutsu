# A `fail` is no longer lost in `sub MAIN` or beside a `LEAVE`

- `sub f { LEAVE cleanup(); fail "no" }; f; next-step()` throws where the `Failure` is sunk. The `LEAVE`
  marked it as handled before, so the program went on. Only `KEEP` and `UNDO` handle it, as they ask the
  value of the block.
- What `sub MAIN` answers is sunk: an unhandled `Failure` or an unsuccessful `Proc` ends the program with
  exit code 1, and an object's own `sink` method runs.
- A program's own `sub RUN-MAIN` is called in place of the core one.
- `--/v=1` passes a plain `IntStr`, and the usage text shows `Str:D` as `<Str>`.
