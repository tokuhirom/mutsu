# `$_ := $y` in a `do` or `try` block ends with the block

- `do { $_ := $y }`, `try { $_ := $y }` and a value-position `if` branch that
  rebinds the topic give the enclosing `$_` back when they end, as a bare block
  does.
