# A hash element store keyed by a Failure throws it

`%h{$f} = 5` with an unhandled `Failure` key stored the entry instead of
throwing, and so did `%h{$f} := 5` and `%h{$f}++`. Rakudo's
`postcircumfix:<{ }>` coerces the key with `.Str`, which throws the Failure's
exception before anything is stored. Reads, `:exists`, `:delete` and compound
assignments already threw. The element assign/bind store and the element
increment/decrement now apply the same Failure-key check as the read side
(`failure_subscript`), so all three die and leave the hash untouched (#21295).
