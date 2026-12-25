# Subscripts of missing places follow rakudo (#23190)

- `%h[*] = 5`, `%h[*]:delete` and `%h[*]:k` of an empty hash address nothing. They died, or reported the hash itself.
- `"abc".NFC[5]` is a `Failure`, a list of positions holds it, and a range past the last codepoint dies. They answered `Nil`.
- `$channel[*]` lists the values of the channel. A `Channel` and a `Promise` have no keys, so `$channel<a>` is a `Failure`.
- An object of a class that is a `Map` names its own class where it refuses a store, and `@a[0]<k> = v` no longer changes such an object.
