# Two regressions the ecosystem sweep of 12-27 found

- `S/<r>/x/`, `s/<r>/x/` and `m/<r>/` in a block that `map`, `grep` or `first`
  runs after the scope of `my regex r` has ended no longer answer "No such
  method 'r' for invocant of type 'Match'" (Data::Dump::Tree, #24846).
- `@!a = @list` in a `BUILD` counts as initializing the attribute every time:
  the second object of a class with `has @!a is required` and its own
  constructor was refused as missing the value (Chemistry::Stoichiometry,
  #24845). `nqp::attrinited` answers the same.
