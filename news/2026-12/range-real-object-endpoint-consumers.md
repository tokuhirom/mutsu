# Every Range consumer reads a Real-object endpoint through `.Bridge`

#20783 taught `for` and the list methods to iterate a Range whose endpoint is
a user object doing `Real`. Other consumers still read the range with the
pure expansion, which cannot call the object's `.Bridge`. List assignment
stored the range as one element, and a reduction gave `^0`. An index gave
`Nil`, and `1 ~~ ^$obj` was False.

These paths now expand the range through the endpoint's `.Bridge`: list
assignment, the operand of a reduction or a zip/cross metaop, a positional
subscript (as the target and as a slice index), a `|` slip, and smartmatch
or `.ACCEPTS`. `.raku` and `.gist` render the endpoint through its own `.raku`
(`0..EC.new(n => 2)`) instead of its type and id (#20925).
