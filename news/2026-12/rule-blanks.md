# Blanks in a `rule` and a `:s` regex match whitespace in more places

A `rule` that is not called by name (`$text ~~ rule { … }`, or a rule in a
variable) ignored a blank at the end of a group, of an alternative and of the
rule itself, so `"a a" ~~ rule { [a ]+ }` stopped after the first `a`. A `:s`
regex ignored the blank before a `|` or a `&`.

The blanks in the pattern of a lookaround now count as well:
`rule { <?before a b> … }` looks for `a b`, where it looked for `ab`. The same
holds between `<(` and `)>`.

A `$( … )` or `@( … )` with a blank next to its brackets, as in
`rule { a $( "b" ) c }`, made the rule fail. Its code is no longer read as a
part of the pattern.
