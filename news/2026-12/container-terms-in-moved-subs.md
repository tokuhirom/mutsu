# Subs read and write a sigilless container term of their own scope

In a unit with a `constant`, a `sub` that uses `my \s = [1, 2]` of its scope
read the `s` of the scope that called it. It reads and writes its own `s` now,
whatever the term is bound to.

Three more binds are followed to their container:

- `my $l; sub f { $l[0]++ }; $l := [1, 2]; f` steps the element; the step was
  lost.
- `$l := $ = 4` binds the anonymous container, so code that captured `$l`
  can assign to it.
- `my $r := s` in a sub or a block binds the container of the term `s` around
  it; assigning to `$r` died.

A term of a value refuses the assignment also where a term of the same name in
the calling scope would take it, and the other way round. A sub, a closure, a
method, a package and an `EVAL` ask what the scope of the term bound it to.
