# `^add_multi_method` on an enum declared in the same `BEGIN`

`Kw.^add_multi_method(...)` on an `enum` that had no method table yet (one
declared in the same `BEGIN` block, before anything else was added to it) died
with "Unknown class for add_multi_method". `^add_method` already gave such a
type an empty class definition to write to; `^add_multi_method` now shares that
step. A bare name string still has to name a registered class.

OEIS::Keywords adds an `ACCEPTS` candidate to its keyword enum this way, so
`use OEIS::Keywords` failed with "An exception occurred while evaluating a
BEGIN" (REA-only sweep cluster `2813c03b`).
