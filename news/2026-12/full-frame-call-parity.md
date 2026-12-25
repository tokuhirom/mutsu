# A sub with a full call frame answers like any other

A sub whose body mentions `callframe`, `CALLER::` or `&?ROUTINE`, or declares a
`my class`, is called with a full frame. Such a call bound its arguments with
rules of its own in places:

- `$p = Nil` through an `is rw`, `is raw` or sigilless parameter stored `Any`
  (or died) instead of the caller's `is default` value or type object.
- A sigilless parameter given the read-only topic of `for 1, 2 { f($_) }`
  accepted an assignment.
- A `str` or `num` parameter accepted a type object.
- Called by its qualified name (`P::f(...)`), a `return` inside a block of the
  sub did not return from it, its `state` was separate from the one `f(...)`
  uses inside the package, and `callsame` in a `multi` found no dispatcher.
- A sub of your own named like a core routine (`one`, `push`, `is`) refused a
  junction instead of running once per value.

`MUTSU_CALL_FRAME=full` now runs every call with the full frame, and a nightly
CI job runs `t/` that way: a difference is a bug.
