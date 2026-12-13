# `.hash` reads a class's own `iterator`

Rakudo's `Any.hash` is `my % = self`, which fills the hash from the object's
`iterator`. mutsu only knew the default one-item list of a plain object, so
`.hash` (and `%$x`) on a class that `does Associative does Iterable` and
declares `iterator` died with "No such method 'hash'" (#21894). It now
builds the hash from the class's iterator; a class without one still dies
on the odd element, as in rakudo. JsonC's `JSON-A` answers `%$json.keys`.
