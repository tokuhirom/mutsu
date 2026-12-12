# A wrap on one routine no longer takes every routine out of TRIR

The routine-entry TRIR doors (the name-keyed cache hit, the parameterless
routine path and `try_call_trir`) declined whenever *any* routine in the
process had ever been wrapped. ADR-0110 §3.3 only asks that a *wrapped
callee* reach its wrapper. Those doors are reached only after the callee was
resolved past its wrap chain: the name-keyed caches never hold a wrapped
routine, and a wrap retires them. Each call a chunk makes already checks its
own callee by name.

The global gate became expensive because NativeCall's `is native` trait
rebinds the routine's `Code.$!do`, which mutsu models as the innermost entry
of the routine's wrap chain. So one native sub declaration anywhere disabled
TRIR for the rest of the run. In #21074's Geographic-names benchmark,
`DSL::Entity::Geographics` loads `Math::DistanceFunctions::Edit`, which
declares three native subs. Its resource loader then decoded a 705 KB JSON
file through JSON::Fast entirely in bytecode, taking 1.83 s instead of
0.08 s.

The doors now decline only while a parse-time `BEGIN` has left a wrap on a
scope routine's static prototype (ADR-20879 R1). That case still needs the
whole-program gate, because a chunk could register such a routine without
adopting its prototype.

`tests/trir_not_gated_by_unrelated_wrap.rs` pins two behaviours:

- an unrelated `.wrap` leaves JSON::Fast's TRIR completion count unchanged;
- a TRIR-eligible routine that is wrapped later still runs its wrapper on
  every call.
