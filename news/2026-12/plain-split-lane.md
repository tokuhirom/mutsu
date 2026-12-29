# Splitting by a list of separators costs less

`$str.split(@separators, :v, :skip-empty)`, the call a tokenizer such as
`Text::CSV` makes for each line, no longer builds a Pair for each adverb or
goes through the general method dispatch when the text and the separators are
plain strings. `@a.append: $str.split(',')` adds the pieces directly, and a
method that tests a list attribute (`@!rows ?? … !! …`) stays in its compiled
body.

`split` also reads its list of separators from a copy once other threads run.
A thread that changed the list during the call could make it die with an
internal error.
