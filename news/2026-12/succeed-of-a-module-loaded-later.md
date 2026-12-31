# A `succeed` reaches the clause in whatever order the modules are loaded

A body with a `when` ends when code that it calls says `succeed`. It did so only
when some unit compiled before it mentions `succeed`: `use Clauses; use Succeeds;`
died with "succeed without when clause", and the reverse order worked. The same
held for an `EVAL` and a `require`. The body now decides when it runs (#25758).
