# The Pairs of a hash share its elements in every list method

`%h.pairs` and `%h.list` handed out Pairs that hold the hash's element containers, but `.sort`,
`.reverse`, `.head`, `.min`, `.pick`, `my @a = %h`, `@a.append(%h)`, `|%h` and the other ways to read
a hash as a list copied the values. A Pair from `%h.sort` therefore kept the old value after
`%h<k> = v`, and `.value = 9 for %h.sort` was refused. They all build their Pairs in one place now
(`Value::hash_pairs`), as Rakudo does (#25471).

- `%h.pairs.Hash`, `Hash.new(%h.pairs)` and `%n.push(%h.pairs)` make a hash with containers of its
  own. A store into the new hash used to change the old one.
- `@a.append(%h)`, `set(%h)`, `bag(%h)` and a `*@a` parameter keep the key objects of an object hash.
- A program that adds its own `multi infix:<op>` (or `prefix`, `postfix`) to an operator it imports
  can call its own candidate. Only the module's candidates were found (#25466).
