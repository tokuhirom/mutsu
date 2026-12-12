# Seq methods that never pull are a row flag

ADR-21132 slice 3 continues. The methods that answer a `Seq` without pulling it
(`WHICH`, `WHERE`, `defined`, `DEFINITE`, `isa`, `does`, `is-lazy`, `cache`, `Seq`) used
to come from a name list, `seq_method_never_touches`, plus two special early returns in
the consumption step. Now their rows carry `RowFlags::LAZY_OK`, and the step asks
`method_table::seq_lazy_ok` the same way it asks `seq_consumes`. The list and the early
returns are deleted. Only `WHAT`, `HOW` and `VAR` stay named, because they are macros,
not methods.

A new TAP test checks, with a counting iterator, that each of these calls leaves the
iterator unpulled, matching raku. Writing it turned up #21448: a statement-level
`$s.Seq;` should sink the `Seq` it returns, as rakudo does.
