# Infix adverbs need no space before them

A colonpair that follows an infix expression's last term adverbs the operator
(`1 pl 2 :x(10)` calls `infix:<pl>(1, 2, :x(10))`), but mutsu only took it when
whitespace separated the two. Without the space (`*+42:foo`, `1 pl 2:x(10)`)
the colonpair was a second term and the parse failed with "Two terms in a row".
Rakudo needs no space there, and neither does mutsu now. This fixes roast
`APPENDICES/A02-some-day-maybe/misc.t` test 1.
