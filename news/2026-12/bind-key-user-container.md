# `%obj<k> := $var` hands a user `BIND-KEY` the variable's container

A `:=` element bind on a user Associative or Positional called `BIND-KEY` /
`BIND-POS` with the variable's value, so a `$v is rw` parameter died with
"expects a writable container", and a parameter that did bind kept a copy:
later writes to the variable never showed through the object. The bind now
passes the variable's shared cell, as an `is rw` argument does.
Hash::MultiValue's suites pass; found by the REA-only ecosystem sweep
(ADR-20342).
