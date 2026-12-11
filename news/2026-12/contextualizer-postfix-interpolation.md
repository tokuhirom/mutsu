# `"@(EXPR)[]"` interpolates in double-quoted strings

A list, hash or code contextualizer followed by a postfix now interpolates in
a double-quoted string, as in rakudo: `"@(1..2)[]"` is `1 2`, `"%(a=>1)<a>"`
is `1`, `"&(&f)(4)"` calls `&f`. The operand is parsed by the same term
parsers ordinary code uses, zen slices (`[]`, `{}`, `<>`) give the whole
value, and without a postfix the text stays literal (`"@(1,2)"`). A `$(...)`
now takes the same postfix chain, so `"$(1, 2)[0]"` is `1` instead of
`1 2[0]` (#21041).
