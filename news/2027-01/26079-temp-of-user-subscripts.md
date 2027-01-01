# `temp $object<key>` is restored, and other subscripts of user classes

- `temp` and `let` of an element that a class answers through its own `AT-KEY` or `AT-POS` restore it at the end of the block. Where the method answers a value, they are refused ("Can only use 'temp' on a container").
- On a subclass of `Hash` with its own `AT-KEY`, `$o{*}`, `$o<a b>:delete` and `$o<a>:k:delete` work.
- `:k` no longer reads the elements through `AT-KEY`.
- `.hash`, `.Hash` and `%$object` take what the object's `hash`, `iterator` or `list` answers; the error for an object without any shows its `.raku`.
