# A method call through a Proxy subclass container calls the FETCHed value

`my $p := P.new(FETCH => ..., STORE => ...)` with `class P is Proxy` and a
`method elems` ran `P.elems` for `$p.elems`. Rakudo FETCHes the container
first and calls the method on the value, so `$p.elems` is the value's
`.elems`; only `$p.VAR.elems` reaches the subclass's method. mutsu now does
the same, also for `self.method` inside a subclass method (#22279).
