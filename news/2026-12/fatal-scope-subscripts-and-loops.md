# `try` and `use fatal` throw a Failure from a slice or a loop element

In a `try` block or under `use fatal`, a subscript that yields a Failure and a
`for` over a list that holds one now throw it, as Rakudo does. Outside such a
scope nothing changes (#23331).
