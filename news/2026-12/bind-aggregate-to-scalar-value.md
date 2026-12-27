# `my %g := $h` binds the hash, not the variable

After `my %g := $h`, assigning to `$h` replaced the contents of `%g` too.
`%g` now stays bound to the hash `$h` held at the time of the bind, and a
rebind (`%g := $h`, `@g := $a`) does the same.
