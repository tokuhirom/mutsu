# `do given $x { when T { f(...) } }` runs in the specialized body again

A routine that is called often is compiled into a specialized body. Since
`do given` in value position became a ladder of tests and jumps, one whose
clauses end in a call (`when Int { f($x) }`, `default { die ... }`) stayed out
of that body, and a multi that only picks another routine this way ran a third
slower. Such clauses are compiled now. A clause that does more than compute and
call no longer keeps the other clauses out either.
