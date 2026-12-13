# A multi candidate's `callframe` is the candidate, and a Proxy-bound variable can be called

When a proto has a block body (`{{*}}`), a candidate dispatched from it runs inside the proto's
frame. `callframe(1).code` from that candidate answered the dispatcher. It now answers the
candidate (`.multi` is True), and `callframe(2).code` is still the dispatcher. `$fn(...)` on a
variable bound to a `Proxy` now FETCHes before the call; it used to die with "No such method
'CALL-ME'". Self::Recursion (dist `_`) needs both (#21662).
