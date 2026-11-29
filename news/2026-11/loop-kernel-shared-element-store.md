# Loop kernels store into captured shared arrays

A loop kernel's body may now store an `Int` into a captured array that
several threads share (`@slots[$t * 16 + ($i +& 15)] = $t * 1000 + $i` in a
`start` block). The store goes through the same shared in-range store the
`IndexAssignExprNamed` op tries first (ADR-18752), which either writes the
word under the container stripes or leaves everything as it was. A store that
store does not serve (a `Str` value, an index past the end, a single-threaded
program) reruns its iteration on the generic path. A region that also reads a
captured array declines, so a bailed iteration's rerun never reads its own
earlier store.

`bench-threads` drops from 202.2M to 154.3M instructions on top of the
captured-read kernels (callgrind; 503.7M before both).
