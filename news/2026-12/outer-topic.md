# `$OUTER::_` is the topic of the block around

`$OUTER::_` (and `OUTER::<$_>`, `$OUTERS::_`, `$OUTER::OUTER::_`) in a body
that has a topic of its own answered that topic. In `for 3 { … }`,
`given 3 { … }`, `with 3 { … }`, a block given to `.map`, a `* < $OUTER::_`
and a routine it is now the topic of the block around, and an assignment to it
changes that block's `$_`.
