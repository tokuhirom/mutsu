# `.List` on a `.map` or `.grep` stays lazy

`(1, 2, 3).map({ ... }).List` ran the callback for every element at once. It is now a List that runs the callback as it is read, as in rakudo and as `.list` already did (#23156).

Readers that took such a List for an empty one, or for a single element, pull it first: `eqv`, `cmp` and `.sort` on nested Lists, `$l<>` on a parameter, `+@a`, a `[$a, $b]` sub-signature in `multi` dispatch, `:exists`, `.Seq`, `.clone` and `.fmt($format, $separator)`.

An empty subscript in a string is the whole value: `"$l[]"`, `"$l<>"` and `"$h{}"` gave the element count or an error for a scalar.

A list in a `$` variable, parameter, attribute or element is one subscript also when a `.map` or `.cache` still backs it (`%h{$l}`, `@a[$l]`), and in a nested store (`%h<a>{$l} = 1`), which took any such list for a slice. `%h{$l}:kv` and `%h{5}:kv` answer the key as written, not a string made from it.

A lazy callback read inside another module calls its own unit's sub when that sub shares its name with a builtin (`sub words`).

A List still to be read keeps the array's old elements when the array is assigned anew (`my $l = @a.map({ ... }).List; @a = 7, 8`), and sees a `push`. A store into an element of a List that an object's `AT-KEY` returned (`$obj<a>[0] = 5`) is refused instead of dropped.
