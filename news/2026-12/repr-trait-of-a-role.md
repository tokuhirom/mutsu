# The pun of a role with `is repr` has that representation

`role R is repr('CStruct') { … }; R.^pun.REPR` is `CStruct`, also for a
parameterized role and for a role reached through `^roles`.
