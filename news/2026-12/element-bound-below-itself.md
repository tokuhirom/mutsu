# An element can be bound to one below itself, and a slice to itself

`%h<n> := %h<n><m>` and `%h<k n> := %h<k n>` ended in a stack overflow or a hang at the next write. The write now makes the element that was bound, so the first gives `{n => {m => ...}}`.

A write through an element also no longer changes the read-only parameter of a conditional: after `if 3 -> $z { @a[0] := $z }`, `@a[0] = 5` is refused, as it was for `my $r := $z`.
