# A class body's `my \k` is its own static; package-block exports carry values

A sigilless `my \k` in a class body is that class's own static, so its
methods no longer read a same-named `my \k` of the enclosing scope (or of
another class of the same package block). A `constant ... is export` (or an
exported `our` variable) declared inside a package block of a module now
imports with its value instead of `(Any)` (#22295).
