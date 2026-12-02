# The parser skips whitespace in one byte pass

The parser skips the blanks between tokens thousands of times per script.
Every precedence level asks for them after its operand, and backtracking asks
again. When the input did start with whitespace, the skipper took the run
with a `char`-by-`char` predicate. It then scanned the run twice more for a
newline: once to decide whether the next token stands at the start of a line,
and once (`rsplit`) for the margin of a Pod block that may start there.

`leading_whitespace` now does it in one pass. It tests ASCII blanks as bytes,
decodes only a non-ASCII character, and records the last newline as it goes.
A unit test pins it to the `char` scan it replaces, Unicode blanks included.

On `bench-threads-serial` the parse goes from 3.09M to 2.94M instructions
(-4.7%).
