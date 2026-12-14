# An inner `my $x` no longer erases the outer `$x is default` / `is dynamic`

A same-named `my $e` in a loop or `if` body removed the outer variable's
`is default(...)` for good, so `$e = Nil` afterwards gave `(Any)` (#22154).
A plain `my $z` anywhere (a sub, a bare block, a loop body) cleared the
outer `$z is dynamic`, and a later `$CALLER::z` died "not declared as
dynamic" (#22155), because the flag sat in one program-wide table keyed by
name. A plain variable's `is dynamic` now lives in the env tier of its
declaration, as its `is default` record does: a shadowing declaration
writes its own mark, a loop or `if` body puts back the outer record when it
exits, and a routine's return or a bare block's exit drops the records of
its own declarations.
