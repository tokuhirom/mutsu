# Multi dispatch ranks a class below every role it does

With `role Op does Base`, `role Unary does Op` and `class So does Unary`, a call
that matched `multi f(Base)` and `multi f(So)` was reported as ambiguous: the
ranking knew the roles a class composes and their direct parents, but not roles
further up the chain, nor the roles of a parent class. Red's `compare` failed
this way in seven of its test files.

A coercion type object such as `Str(Int)` now matches and ranks as its target
type. It used to match its source type too, so `Str(Int) ~~ Int` was `True` and
`multi f(Str)` / `multi f(Int)` was ambiguous for it.
