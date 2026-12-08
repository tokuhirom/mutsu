# A user `infix:<!!>` no longer breaks `?? !!` conditionals

Declaring an `infix:<!!>` (Operator::defined-alternation does) made every later
`?? !!` conditional fail to parse: the then-branch's expression parser took
the closing `!!` as the user's operator. Rakudo parses the then-branch with
`$*GOAL` set to `'!!'`, and its infix stopper ends the branch there. The
parser now tracks the same goal while it parses a then-branch, and the user
infix match refuses `!!` inside it (#20455). As in rakudo, a parenthesized
group in the then-branch does not reset the goal.
