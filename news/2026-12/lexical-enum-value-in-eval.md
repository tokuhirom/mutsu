# `Color::green` of a `my enum` in an `EVAL`

The qualified name of a value of a `my enum` now names it in an `EVAL` too.
`my enum Color <red green>; EVAL 'Color::green'` died with "Could not find
symbol '&green' in 'Color'", while the bare `green` worked.
