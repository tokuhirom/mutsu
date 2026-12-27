# More methods with branches stay compiled

Two shapes used to send a method back to the interpreter on every call:

- `my $x` of the same name in two branches (`if … { my $k = … } else { my $k = … }`);
- a `with` whose condition is false.

Both now run as compiled code.

Three more things no longer send a compiled method back to the interpreter:
arithmetic and comparisons between a `Rat` and a `Num` (also of array elements
that sit in containers), a stored `@objs>>.sign`, and
`my @r = @p.kv.map(-> $i, $p { ... })` whose block first met one type of element
and then another.
