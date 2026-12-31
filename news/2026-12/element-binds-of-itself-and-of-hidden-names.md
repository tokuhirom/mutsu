# Elements bound to themselves and to names that hide another

`@a[0] := @a[0]` and `%h<a> := %h<a>`, where the element does not exist yet,
crashed the program at the next read: the element held a reference that led
back to itself. It gets a container of its own now, also with `.BIND-POS` and
`.BIND-KEY` (#25827).

`@e[0] := &f` binds the `&f` in scope. When a closure used an outer variable of
the same name, a parameter `&f` or an inner `my $x` was passed over, and the
element was bound to the outer one or to a copy (#25828).
