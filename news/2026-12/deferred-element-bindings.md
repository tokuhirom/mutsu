# Writes to elements that hold a type object or do not exist yet

- `my %b = q => Any; %b<q>[0] = 8` lost the write without an error. A nested store, positional or associative, now creates the container in the entry, as it does for a missing entry. An entry that holds `Mu` refuses it.
- `my $l = ($x, 3); $l[0][0] = 8` writes `$x`.
- An element bound to an element that does not exist yet (`@b[1] := @a[3]`, `@l[1] := %h<z>`) shares the container that the first write creates, whichever side writes, also through `++`, `~=`, `//=` and nested stores. A hash initializer (`my %b = q => %h<z>`) copies such an element instead.
- `[g(), 3]` copies the value that an `is rw` routine answers, so writing to the new array no longer changes the routine's variable.
- `has @.a handles <AT-POS>` and `has %.a handles <AT-KEY>` answer the container of the element: `$obj[0]++`, `my $x := $obj<k>` and `is rw` parameters reach the attribute (#24877).
