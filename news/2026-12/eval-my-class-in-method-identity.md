# A `my class` in a method's `EVAL` names itself on every run

When a method ran the same `EVAL` string that declares a `my class` three or
more times, the class's own name inside its body (an attribute trait such as
`is default(FD)`, a `BEGIN`, a default expression) named the class an earlier
run had declared, so `$o.x = Nil; $o.x === FD` turned `False` from the third
run (#23047). The declaration now binds its qualified name to the class being
declared before the body runs.
