# `&` variables are targets of a list assignment

- `(&f, $x) = { 5 }, 6` assigns to an existing `&f`. It died with "Cannot
  modify an immutable Package" (#23326).
