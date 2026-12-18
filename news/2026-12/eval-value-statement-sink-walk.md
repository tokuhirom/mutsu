# EVAL skips the sink check of its value statement

The last statement of an `EVAL` string is its value, so it never draws a "Useless use ... in
sink context" worry. The parser still built that worry, with its source pointer, and then threw
it away. It now knows the value statement up front and passes over it. This saves about 1.5% of
a Brute-force-style `EVAL` (#22586). The worries for the statements before it are unchanged.
