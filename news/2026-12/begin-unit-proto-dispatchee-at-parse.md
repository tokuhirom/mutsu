# A BEGIN adding a dispatchee to the unit's proto runs at parse time

A `BEGIN`, top-level or nested in a routine, that calls `add_dispatchee` on a `proto` of the
program's top level now runs at parse time (#20895, ADR-20879 R1). The dispatchee goes onto the
`proto` declaration's static prototype. The unit's registration of the `proto` starts from that
prototype, as rakudo's compile-time proto object carries it.

```raku
proto p(|) {*}; multi p(Int $x) { 'i' }
sub f { BEGIN &p.add_dispatchee(sub (Str $) { 's' }); 1 }
say p("a");   # s (was: Cannot resolve caller p(Str:D))
```

The `BEGIN` used to stay in the BEGIN-time prologue, where the dispatchee was lost. The
compile-time refutation of calls no declared candidate takes now leaves such a `proto` unjudged,
since the unit's tree no longer shows the `BEGIN`.

A `proto` that a deeper scope adds candidates to is not prototyped. rakudo derives that scope's
dispatcher from it, which mutsu does not model yet (#20908).
