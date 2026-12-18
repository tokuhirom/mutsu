# A `my` typed with a user class or role stores its value directly

A declaration such as `my C $z = $x`, typed with a user class or role, now
stores its initial value through the direct declaration store
(ADR-22584 slice 2). Its own type check has already matched the value, so
the generic store, which checked it a second time, is skipped. Later
stores to the variable are still checked. A sub whose body is
`my C $z = $x; $z` costs 14,360 instead of 17,964 instructions per call, and
with a role type 17,105 instead of 20,674 (callgrind, profiling build).
Untyped declarations cost the same as before.
