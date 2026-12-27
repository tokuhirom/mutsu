# Faster smartmatches in blocks

`{ $_ ~~ 3 }` and `{ $_ ~~ 'x' }` compare directly when the value is an integer
or a string, and a block with such a body is called without a full frame.
`.grep({ $_ ~~ /x/ })` no longer builds each match's captures to decide whether
the element is kept.
