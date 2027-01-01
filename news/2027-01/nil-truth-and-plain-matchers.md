# `.first(...).defined`, `$x.Bool` and `.grep(Int)` cost less

Asking `Nil` or an undefined value for `.defined`, `.so`, `.not` or `.Bool` is answered at the call site, as it already was for objects. So are `.first` and `.grep` on an array when they are given a number, a string or a type instead of a block.
