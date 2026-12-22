# A multi call with a named argument reuses its winner

A `multi` sub call that passes a named argument (`f($i, k => 1)`), or whose
winner has a named parameter the call leaves out, now goes straight to the
winner that the same argument names and types picked before, and binds it as an
`only` sub is bound. Before, every such call resolved the family again and a
call that left the argument out went through the general binder. In callgrind a
call that passes the argument retires about 11,000 instructions instead of
17,000, and a call that omits it 9,100 instead of 24,600 (#22600).
