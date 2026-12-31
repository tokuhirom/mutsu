# `given`/`when` ladders run inside compiled method bodies

A `given` whose clauses test literals or type names (`when 1`, `when 'a'`, `when Int`) and only
compute, return or store into a variable of the body stopped the compiled body of a hot method on
every call, and the frame ran the ladder. The compiled body now runs it: an `Int` literal is a
machine compare, a type name asks the same per-kind memo as `$x ~~ Int`.

So does the body of a `given` or `with` that only reads its topic in an operator, as in
`with $a { $_ + 1 } else { 0 }`.
