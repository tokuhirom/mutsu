# A 0-arg built-in method on a scalar is answered at the front of its call site

`$s.chars`, `$i.abs` and the other zero-argument built-in methods on a
`Str`, `Int`, `Num`, `Rat`, `FatRat`, `Complex` or `Bool` receiver were already
answered by the method-site lane from a memoized method-table row, but only
after the call site's whole preamble had run: the named-argument steps, the
method-site inline cache's arming, the ctor front and the `.VAR` check, each
declining such a receiver in turn, and then the lane's guard re-deciding the
same questions.

`vm_scalar_row_front` now answers the call first thing in the site, from the
memo the lane filled under the current registry write generation, through the
same `method_table::invoke_on_inert_scalar` call and behind the same per-call
guard (no accessor-ref marker, no pending writeback, no user `^find_method`, no
wrap chain reaching the receiver, the site's static verdict). A row answer that
is a warning or an error, and any memo miss, still go down the lane's path.
This is part of the `bench-class` work in #19293.
