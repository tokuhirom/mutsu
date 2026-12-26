# `my @x is C` works as an argument

`f (my @x is C), 1`, `(my @x is C).elems` and `if my @x is C { }` died with
"Cannot modify an immutable C". The variable starts with an empty `C`, as it
does in a statement of its own (#24343).
