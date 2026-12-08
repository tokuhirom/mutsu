# A quoted `>` in a lookaround no longer hides the next alternation branch

The LTM alternation splitter ignored quotes inside `<...>`, so in
`\s+ <!before '>' | '~'> | <.ws> '>' <.ws>` the quoted `>` closed the
lookahead and the following `'` opened a "string" that swallowed the next `|`.
The two branches became one, and DOM::Tiny's CSS selector grammar could not
parse any combinator (`ul li`, `ul > li`): about 40 of its test files got
`Nil` instead of the elements they select. Quotes are now delimiters inside a
lookaround (`before`/`after` and their `?`/`!`/`.` forms), the same rule the
group scanner already applies. Found by the REA-only ecosystem sweep
(ADR-20342).
