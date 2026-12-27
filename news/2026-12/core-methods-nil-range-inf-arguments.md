# Core methods given `Nil`, a range or `Inf`

`8.roots(Inf)` no longer ends in an internal error, a pair is ordered by its
text against a range (`(a => 1) ~~ 0..1` is `False`), `rotor` uses the counts of
a range round by round, `polymod` by zero dies only when that digit is read,
`tree` takes a range or a list as a number of levels, `splice` of a native array
reads any count, `AT-POS(Inf)` answers an `X::Item`, and `Inf ** -2` is a
numeric underflow (#25141).
