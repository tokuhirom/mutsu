# A nested sub call follows its caller's static link

A `my sub` declared inside a routine reads the declaring activation's
variables through hidden aliases. Every call entry selected those cells by
walking the caller's env chain by name, once per free variable, and the walk
was as deep as the call chain. In `JSON::Fast`'s `to-json`, where `jsonify`
and the `pretty-*` helpers call each other recursively and each closes over
seven of `to-json`'s lexicals, that selection was about 11% of an encode.

The selection now follows the static link when it can. When the caller is the
declaring routine itself, or a nested sub already linked to the declaring
activation (a sibling or a recursive call), the latest live activation's
recorded cells are exactly what the by-name walk would answer, and the call
takes them directly. The link is recorded only when a call's cells are exactly
that activation's record. Anything ambiguous falls back to the by-name
selection: several declarations sharing one compiled body, another declaration
of the same sub name, a variable the record has no cell for, a block caller or
a code value with its own captured env. A debug build checks every
static-link answer against the by-name selection.

On the encode workload (`to-json` of the `bench-json-fast-encode` document,
profiling build, warm, callgrind slope over 20 → 60 encodes), the cost per
encode fell from 4.640M to 4.081M instructions (-12.0%). The call-entry
binding fell from 31.2M to 5.2M instructions over 60 encodes (#20411).
