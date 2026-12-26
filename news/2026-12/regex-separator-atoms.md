# `%` takes any atom as its separator, in a `rule` too

`rule expr { <term>+ % $<op>=(<[+-]>) }` died with "No such method 'op'": the
pass that adds a rule's whitespace took the `$` alone for the separator. An
alias, a group in parentheses, `$name` and `\x[2C]` are now read as one atom.
`/\d+ % \x[2C]/` and `/\d+ % [ ']' | ',' ]/` no longer fail to compile in any
kind of regex.
