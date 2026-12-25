# A HyperSeq is read once, and named dynamic aggregates bind

A `HyperSeq` or `RaceSeq` that a method has iterated (`.list`, `.elems`,
`.sum`, `.sort`, ...) now throws `X::Seq::Consumed` when it is read again, as
in rakudo. The methods that cache (`.cache`, `.gist`, `.Str`, a subscript, a
binding to `@a`) keep the elements, so any number of reads can follow. mutsu
used to allow every second read except of `.iterator` (#24283).

`sub f(:@*A)`, `:%*H` and `:&*C` take the argument of that name. The call was
refused with "Unexpected named argument".

`any(1, (2, 3).hyper).gist` shows the sequence in parentheses: `any(1, (2 3))`.
