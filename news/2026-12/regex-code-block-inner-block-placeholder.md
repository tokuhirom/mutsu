# A block nested in a regex code block takes its own placeholders

A regex code block (`{ ... }`, `<?{ ... }>`) takes no signature, so a
placeholder written directly in it is an `X::Placeholder::Block` error. mutsu
also reported a placeholder written in a block *nested* inside the code
block, such as `<?{ @words.map({ $^word }) }>`, although that inner block
takes the placeholder as its own parameter. Regex::FuzzyToken's tokens did
this, so the module did not load (#21789).

The regex source scan now counts a placeholder as the code block's own only
when no further block lies between them. A `{` right after a term inside the
code (`%h{$^k}`) is a subscript, not a block, so that case is still an error.
