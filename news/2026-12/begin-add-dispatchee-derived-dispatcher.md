# A BEGIN's add_dispatchee through a scope's derived dispatcher stays in that scope

A scope that declares its own `multi` candidates under an outer `proto` sees
a dispatcher derived from the outer one, and `&name` there is the derived
one. A parse-time `BEGIN` that calls `add_dispatchee` through it now changes
only that dispatcher, as on rakudo (#20908):

```raku
proto p(|) {*}; multi p(Int $x) { 'i' }
sub f { multi p(Rat $) { 'r' }; BEGIN &p.add_dispatchee(sub (Str $) { 's' }); p('a') ~ p(1.5) ~ p(1) }
say f();                        # sri
say &p.cando(\("a")).elems;     # 0 (was 1: the dispatchee leaked to the outer family)
```

The derived dispatcher gets a static prototype keyed by the site of the
scope's first candidate (ADR-20879 R1). The `BEGIN` runs at parse time
instead of in the prologue. Its dispatchees go into that prototype, and each
entry of the scope adds them to the family the scope sees.
