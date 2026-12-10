# A nested BEGIN adding a dispatchee to a scope proto runs at parse time

A `BEGIN` nested in a routine that calls `&proto.add_dispatchee(...)` on a
`proto` of its scope used to stay in the BEGIN-time prologue ("it keeps a
routine of its scope past its run"). It now runs at parse time, as on rakudo
(ADR-20879 R1, slice 2).

The proto declaration carries its site in its compiled plan. After the
parse-time run, the loader takes the dispatchees the run added to its copy of
the family off the registry and into the site's static prototype
(`ScopeRoutinePrototype::dispatchees`). Each registration of the proto, the
run's on every entry of the scope and the loader's for a later `BEGIN`, adds
them back. A same-named family outside the scope does not see them.

`t/control/begin-prologue-inner-calls.t` now keeps no BEGIN in the prologue.
