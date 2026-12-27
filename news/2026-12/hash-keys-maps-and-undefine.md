# Hashes: own keys, type checks, Maps that stay as they are

10,000 one-line programs over typed hashes, object hashes, shaped hashes and Maps
were compared with rakudo (#24928).

- `.join` of an object hash (`my %h{Rat}`) prints its keys, not the internal
  spelling (`Rat|3/2`), and `--«%h` no longer damages them.
- `%h<1>:k` gives the allomorph `<1>`, and `%h{"1"}:k` the string.
- `undefine @a` in a closure empties the captured array or hash, and
  `undefine @!a` the attribute. Both did nothing.
- `undefine %m`, `%m .= grep(...)`, `%m (|)= ...`, `.BIND-KEY` and `.classify-list`
  no longer change a `Map`.
- `.classify-list`, `.push` and chained stores (`%h<a><b> = 1`, `%h<k>.push(5)`)
  check the key and value types of the hash, also when one call pushes a new key
  twice.
- `-«%h` answers a hash of the operand's type.
- `%h{*}` names every entry of a shaped hash (`my %h{Str;Int}`), with adverbs too.
- `%h.VAR.^name` and `@a.VAR.^name` name the parameterized type (`Hash[Int]`).
