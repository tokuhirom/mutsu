# A rejected parse alternative allocates nothing for its description

mutsu's parser backtracks: it tries the alternatives of a construct in order
and builds a parse error for each one it rejects, even on a parse that
succeeds. A 66-line script (`bench-threads-serial`) made about 1,500 of
them. Each error held its one "expected ..." description in a one-element
`Vec`, so every rejected alternative cost a heap allocation and a free. An
ordered choice also copied the descriptions of every alternative that tied
for the best error into one list as it went, though a choice that ends up
matching never reads that list.

A parse error's descriptions are now an `Expected` list, which keeps zero or
one description inline and allocates only for a second. A tie keeps each
alternative's list whole and merges them only when the error is reported. The
descriptions stay in the same order, so every message renders as before.

On `bench-threads-serial` the parse goes from 3.15M to 2.89M instructions
(-8.5%), about 1,100 per source byte.
