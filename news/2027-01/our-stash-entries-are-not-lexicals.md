# `OUR::` entries made by a write no longer hide a variable of the same name

`%OUR::v<a>++` in a class that declares no `our %v` makes an entry in the class's stash. Since the fix of `@OUR::v` and `%OUR::v`, a plain `%v` in the class read that entry instead of the file's variable. `OUR::<$v>` in a method now finds what `$OUR::v` made there, and an `EVAL` or a parameter's default in a role's method finds the role's entries.
