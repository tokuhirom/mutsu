# An element assignment no longer runs a read-only postcircumfix candidate

rakudo dispatches `$obj[$i] = $v` as the three-argument assignment form
`postcircumfix:<[ ]>($obj, $i, $v)`. A candidate that only reads, such as a
two-argument one or a slurpy slice reader, is never called for it: CORE's
candidate wins and assigns through `ASSIGN-POS`.

mutsu ran a probe before every element store. It called the user's
two-argument candidate in a capture mode, to learn which index a delegating
candidate (Array::Rounded's rounding) hands to the CORE routine. That ran
upstream NativeCall's `postcircumfix:<[ ]>(CArray:D \array, $pos)`, and with
it the `AT-POS` reader, on every `CArray` store, before `ASSIGN-POS`. It also
ran any user read candidate's side effects on an assignment.

The probe now runs only when the assignment form for that target and index
resolves to a candidate that takes the assigned value. On the Find-clusters
`copy-to-carray` path (#21074) a `CArray[num64]` element store drops from
115.1k to 41.5k instructions; 3000 copies of a 100-element list take 1.58 s
instead of about 5.3 s.
