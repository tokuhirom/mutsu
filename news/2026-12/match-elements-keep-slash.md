# Matching elements against a regex keeps the caller's `$/`

`"xx" ~~ /x/; <a b>.grep(/b/); say $/` printed `｢b｣`. As in Rakudo, a regex
that is only a part of a test now leaves `$/` alone: the elements that `.grep`
and `.first` read, a junction (`"b" ~~ /a/ | /b/`), a list, a Pair, and the
`X~~`, `Z~~` and `»~~»` operators, which now answer the `Match` too. From 6.e
on, a `.parse` that fails inside a closure keeps `$/` as well.
