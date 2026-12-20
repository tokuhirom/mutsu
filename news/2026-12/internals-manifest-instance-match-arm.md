# The internals manifest reads a payload_op arm that matches on the operation

`scripts/gen-internals-manifest.py` builds the site's value-kind table
(`site/content/types.json`) from `payload_op` in the NaN-box module. Since
`Kind::Instance` started recycling dying objects, its arm is a `match op { ... }`
instead of a single `gc_op::<T>(bits, op)` call, and the generator stopped
with `Kind variants with no payload_op arm: Instance`, failing CI's
wasm-e2e job and the Pages build on main (#22868). It now reads the storage
from the bump arm inside such a match.
