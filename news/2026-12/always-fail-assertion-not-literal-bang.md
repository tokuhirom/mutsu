# `<!>` no longer matches a literal `!`

`<!>` is the always-fail assertion. The parser represents it as a named call
to `!`. When that name resolved to no rule, the call fell through to the
"unknown name matches as literal text" fallback in `regex_builtin_named`.
So `'!' ~~ /<!>/` matched, and it filed a `!` capture.

Alma's grammar has a `postfix` method that ends in `return /<!>/(self)` when
nothing matches. In `1 != 2`, that method ate the `!` of `!=` as an empty
postfix, and the action then died with `No such method 'identifier'`. `<!>`
now never matches. This also covers the forms that the parser folds into
`<!>`: an empty `@array` alternation, `<!|b>`, and an aliased negated subrule.
