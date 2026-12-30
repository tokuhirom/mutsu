# A write to an inner variable no longer reaches an outer one of the same name

When an enclosing scope had another variable of the same name, some writes to
the inner one went to the outer one, or were lost: `@d>>++` and `@d[0;0] = 7`
with an outer `@d` that is bound (`my @d := @x`), `$e<a>++`, `$e.push(4)` and
`$e{1;2} = 1` on a fresh `my $e`, and any element store when the outer `$e` is a
parameter that stands for an element that does not exist yet. An anonymous
`sub` that holds a closure also saw the outer array instead of the inner one.
