# IterationBuffer is a storage view, and a list's storage knows its type

ADR-12700 (accepted 2026-12-03) settles the two representations
`IterationBuffer` had in mutsu. The `$!reified` view of an Array's storage
was one. What `IterationBuffer.new` and `nqp::create(IterationBuffer)` built
was the other: an instance keeping its elements in an attribute, with special
cases for it across a dozen runtime files.

- **One representation.** `IterationBuffer.new` and
  `nqp::create(IterationBuffer)` now build a view of a fresh storage node, like
  the `$!reified` view of an Array.
  - A view answers `IterationBuffer`'s own methods (`push`, `AT-POS`,
    `BIND-POS`, `List`, `Slip`, ...) rather than `List`'s.
  - It names its type `IterationBuffer` and smartmatches only
    `IterationBuffer`, `Any` and `Mu`.
  - It renders as its elements' List with `.IterationBuffer` appended, as
    rakudo does.
  - A `VMArray`-REPR subclass keeps the attribute storage it needs.
- **The storage records its type.** `nqp::getattr($list, List, '$!reified')`
  answers what was created or bound into the slot, not what wraps it:
  - an `IterationBuffer` for an Array and for a List built at run time
    (`List.new`, `.List`, a comma list that splices a Slip);
  - a raw `VMArray` for a comma list and an `nqp::list`;
  - whatever a `bindattr` installed. So a List bound with an
    `IterationBuffer` keeps it (its `.WHICH` used to die), and an Array bound
    with an `nqp::list` reads raw.
- **No more re-pointing.** A view cannot be re-pointed after a storage bind,
  as the old instance was. The compiler's handle rebind (ADR-12666 §9)
  therefore now also covers a handle declared in place,
  `nqp::bindattr(@result, List, '$!reified', my $buffer := ...)`, which is
  JSON::Fast's `parse-array`. TRIR now emits the same rebind, so routines
  like it stay on the typed path.

An Array over storage that an `nqp::` op grew still renders the null slots as
`Mu`/`Nil` instead of `Any`; that is #20085.
