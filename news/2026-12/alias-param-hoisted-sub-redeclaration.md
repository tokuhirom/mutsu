# A sub typed by a nested-class alias is not its own redeclaration

`unit module M; class Inner::Thing {}; my constant Thing is export =
Inner::Thing; sub take(Thing $x) is export {...}` stopped loading with
"Redeclaration of routine 'take'" once #21818 taught the compiler to settle
such an alias to the class it names (`M::Inner::Thing`). The hoist pass
registers the sub before it has seen the alias, the source-order pass
afterwards with the resolved type, and the two registrations' fingerprints
no longer matched, so the second was taken for a redeclaration.

The compiler now pairs a hoisted plan with its source-order compile by the
declaration as written, and records the hoisted twin's fingerprint on the
source-order plan, so its registration recognises the `&take` the hoist pass
installed as its own (#21926).
