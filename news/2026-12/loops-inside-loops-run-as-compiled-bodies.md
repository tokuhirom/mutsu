# Loops inside loops run in specialized bodies

A hot method or sub is now specialized with its nested loops: a `while` or a
`loop { }` inside another loop used to leave the outer loop to the
interpreter. `my ($a, $b) = f()`, `%h.item` and the arithmetic of `my int`
variables run there too.

With this, the HTML tokenizer of #24087 takes 90 ms on its large page instead
of 109, and a tag with 500 attributes 5.6 ms instead of 9.2. A nested sub that
calls itself also recurses deeper: 51,000 levels instead of 34,000.
