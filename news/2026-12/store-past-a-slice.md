# `%h<a b><x> = 5` no longer makes a key `"a b"`

A slice in the middle of a chained store was taken for one key. mutsu now does
what Rakudo does: a `{ }` after a slice is refused ("Type List does not support
associative indexing."), since a slice is a List, and a `[ ]` after it picks one
of its keys, so `%h<a b>[1]<x> = 5` is `%h<b><x> = 5`. This also covers
`%h<a><b c>[1] = 5`, `%h{*}[0]<x> = 5`, `%h<a b>[*-1] = 5` and a Junction as a
key before the last subscript.

Fixed with it:

- `die 1, 2` and `fail 1, 2` give their exception a `Capture` as payload, a
  named argument they do not know (`fail :a`) is refused, and
  `die $text, :without-backtrace` reports the text alone.
- `fail X::Foo` with a type object says "Failed with undefined X::Foo".
- An object with its own `AT-POS` is handed `True`, a member of an enum or
  `<3>` as it was written, not the plain `Int`.
- `Supply.wait` throws a quit with `X::Await::Died` mixed in, as `await` does;
  a live supply that quit made it answer the exception.
- `:p`, `:kv`, `:k` and `:v` of `[ ]` work on an object with its own `AT-POS`
  that is not `Positional`, and ask any such object only for the elements the
  subscript names. `:!p` reads a missing element through `AT-POS` or `AT-KEY`,
  and `$obj[1.5]:delete` hands `DELETE-POS` an `Int`.
- `$obj[*]` of an object with its own `AT-POS` asks for its `.list`, and
  `$obj[**]` answers the object.
- An adverb after a Junction or a list in an item works on such an object, and
  `:delete` answers what its own `DELETE-KEY` returned.
- A Failure that an operator, `say` or an interpolation throws is `.handled`
  afterwards.
- `$c()` as a statement sinks what the code object answers: a `sink` method
  runs, a Seq is read and a Failure throws, also when a block hands the value
  back in a variable (#24885).
