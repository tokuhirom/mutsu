# `<statement:if>` calls the rule named `statement:if`

Raku's `deflongname` reads a bare colonpair as part of a subrule's name. So
`<statement:if>`, with no space after the colon, calls the proto candidate
`statement:if` directly. Only `<name: args>`, with the colon set off from what
follows, passes arguments.

mutsu split at the first lone colon, so `<s:a>` was read as a call to `s` with
the argument `a`. At compile time that reported `a` as an undeclared routine.
When a sub named `a` existed, it called the proto `s` with that sub's value,
and the capture was filed under `s` instead of `s:a`.

The runtime lookup, the regex source tree and its RakuAST view now keep the
colonpair on the name. `Q|/<s:a>/|.AST` builds a `RakuAST::Name` with a
`ColonPair::True("a")`, as rakudo does. Alma's `else if`
(`<else=.statement:if>`) now parses.
