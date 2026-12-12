# `.first`/`.head`/`.tail` assignment refuses an immutable target

`@a.first(* > 100) = 5` with no matching element, and `$list.head = 9` or
`.tail = 9` on an immutable `List`, were silent no-ops. Rakudo refuses both
with `X::Assignment::RO`: a `first` that matches nothing leaves `Nil`
("Cannot modify an immutable Nil value"), and a bare element of a `List` is
not a container ("Cannot modify an immutable Int (1)"). The lvalue rows now
raise the same errors, while a container element of a `List` (`(1, $x)`) is
still written through (#20661).
