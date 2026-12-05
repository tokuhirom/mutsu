# A parse-time BEGIN may name a core exception type

A top-level `BEGIN` that named a `::`-qualified core type, such as
`X::StubCode`, `X::UnitScope::Invalid` or `CX::Next`, waited for the
BEGIN-time prologue, and so did every compile-time effect after it (#20166).
roast's `S06-advanced/stub.t` does this with `BEGIN throws-like 'sub foo;',
X::UnitScope::Invalid`.

Such names now count as core names. Accepting them uncovered a latent hole.
`throws-like`, `eval-lives-ok` and `eval-dies-ok` `EVAL` a string argument
where they are called, and the names in that text are invisible to the scan.
A parse-time `BEGIN` could therefore run `throws-like 'helper()'` before the
unit's `helper` existed. Such a call now counts as dynamic reach, as an `EVAL`
does: it runs at parse time only while the unit has declared nothing.
