# ADR-12700: `IterationBuffer` is a storage view, and a list's storage knows its reified type

- **Status**: Accepted (approved by the maintainer, 2026-12-03)
- **Date**: 2026-12-03
- **Issue**: [#12700](https://github.com/tokuhirom/mutsu/issues/12700)
- **Builds on**: [ADR-12666](12666-raw-vm-collections-are-a-view-of-shared-storage.md)
  (raw VM collections are a view of shared storage; §8 introduced `Kind::VmIterBuf`, §9 the
  `bindattr` handle rebind and left this question open)
- **Related**: [#12672](https://github.com/tokuhirom/mutsu/issues/12672) and
  [#12824](https://github.com/tokuhirom/mutsu/issues/12824) (bindattr shares storage; both
  closed), [#12813](https://github.com/tokuhirom/mutsu/pull/12813) (the view's MRO)

## 1. Question

mutsu has two shapes for one Rakudo type:

- the `$!reified` view of an `Array`'s storage, a `ValueRepr::VmIterBuf` over the Array's
  `Gc<ArrayData>` node (ADR-12666 §8);
- what `IterationBuffer.new` and `nqp::create(IterationBuffer)` build: an `Instance` holding its
  elements in an `__mutsu_iterationbuffer_items` array attribute.

About a dozen runtime files special-case the instance shape (`nqp_backing.rs`,
`nqp_ops_list.rs`'s `repoint_backing_array`, `nqp_ops*.rs`, `iterator_protocol.rs`,
`boot_collection.rs`, `nqp_create.rs`, `native_ctor`, the `IterationBuffer` method rows, ...).

The two shapes are mostly indistinguishable by now: the name, the MRO, `eqaddr` across a
`bindattr`, and push/elems/`List` all match Rakudo. **What still differs is which type a
`$!reified` slot answers**. mutsu derives it from the *wrapper*: an `Array`'s storage reads as
an `IterationBuffer`, a `List`'s as a `BOOTArray`. Rakudo keeps what was actually created or
bound there.

So the questions are:
1. Should `IterationBuffer.new` build the view kind and retire the instance shape?
2. Where does "which type is this storage" live?

## 2. Evidence (Rakudo 2026.11, `use nqp`)

The type is read without crossing an HLL boundary, which would hllize a `BOOTArray`:
`nqp::eqaddr(nqp::what(v), IterationBuffer)`, else `nqp::islist(v)`.

| `nqp::getattr(X, List, '$!reified')` for X = | Rakudo | mutsu (main, 2026-12-03) |
| --- | --- | --- |
| `my @a = 1, 2` | IterationBuffer | IterationBuffer |
| `(1, 2)` (a literal List) | raw | raw |
| `List.new(1, 2)` | **IterationBuffer** | raw |
| `Array.new(1, 2)`, `<a b>.Array` | IterationBuffer | IterationBuffer |
| `(1..3).List` | **IterationBuffer** | raw |
| a `List` bound with `nqp::list(...)` | raw | raw |
| a `List` bound with `IterationBuffer.new` | **IterationBuffer** | raw (`BOOTArray`) |
| an `Array` bound with `nqp::list(...)` | **raw** | IterationBuffer |
| an `Array` bound with `nqp::create(IterationBuffer)` | IterationBuffer | IterationBuffer |

On mutsu, the `List <- IterationBuffer.new` row also loses the type's methods:
`nqp::getattr($l, List, '$!reified').WHICH` dies with "No such method 'WHICH' for invocant
of type 'BOOTArray'".

Two facts follow:
- The reified type is a property of the **storage**: it is what was created or bound into the
  slot, not what the wrapper is.
- A runtime-built `List` (`List.new`, `.List` of an iterable) is `IterationBuffer`-backed, as
  every `Array` is. Only a literal `List` and an `nqp::list` are raw `VMArray`s.

A subclass `class B is IterationBuffer {}` refuses positional operations in Rakudo ("This
type (B) does not support positional operations"), as in mutsu: only `IterationBuffer` itself
has the `VMArray` REPR.

## 3. Decision

### 3.1 `IterationBuffer` is always the view kind

`IterationBuffer.new(...)` and `nqp::create(IterationBuffer)` build a `VmIterBuf` over a fresh
`ArrayData` node. The `__mutsu_iterationbuffer_items` instance shape, and every special case
that reads it, are removed. A subclass of `IterationBuffer` stays an ordinary instance with no
element storage, which is what Rakudo gives it.

`nqp::bindattr(OBJ, List, '$!reified', $ib)` with a `VmIterBuf` operand works like any raw
handle under ADR-12666 §9:
- the contents move into OBJ's node;
- the handle variable is rebound to OBJ's storage view;
- `eqaddr($ib, getattr(OBJ, ...))` stays true.

`repoint_backing_array`, the instance's own re-pointing of its items attribute, goes away with
the instance shape.

### 3.2 The storage node records its reified type

`ArrayData` gains one field, `reified: ReifiedKind`, which is `IterationBuffer` or `VmArray`.
`Value::raw_storage_view` answers `VmIterBuf` or `VmArray` by that field instead of by the
wrapper's `ArrayKind`. The rows of §2 then hold:

- **Default `IterationBuffer`.** Rakudo builds runtime lists and every Array through an
  `IterationBuffer`, so that is the default for a node.
- **`VmArray` where Rakudo makes a raw `VMArray`:**
  - the `nqp::list` family and the `boot*` collection ops (ADR-12666 §3.2);
  - a literal `List` (the compiler's list-literal construction);
  - the node that receives a `bindattr` of a raw `VMArray` handle.
- **`IterationBuffer` again** when a `bindattr` binds a `VmIterBuf` handle (§3.1).

The field travels with the node: the copy-on-write clone and the GC trace treat it like
`declared_type`. It never changes the node's elements or identity.

### 3.3 What does not change

- A `VmArray` handle still answers `BOOTArray` and `islist`.
- A `VmIterBuf` handle still answers `IterationBuffer` with MRO `IterationBuffer Any Mu`.
- The handle rebind and its accepted residual divergence (ADR-12666 §9) are unchanged.
- No `Value` kind is added and no `unsafe` code is touched.

## 4. Consequences

- **Gains.**
  - One representation per Rakudo type.
  - The `$!reified` type matches Rakudo in every row of §2, including the `WHICH` failure.
  - Removing the instance shape deletes the special cases listed in §1, which drifted before
    (the nqp list ops each re-implemented "an IterationBuffer instance keeps its items in an
    attribute").
- **Cost.**
  - One byte in `ArrayData`, where an alignment hole is expected; the `Value` size is
    unchanged.
  - One extra field read in `raw_storage_view`, replacing the `ArrayKind` match.
  - A literal `List`'s construction sets the field once.
  - The `nqp::push` lane of an `IterationBuffer` stops doing an attribute lookup per op (its
    storage is the node itself), so the JSON::Fast parse path gets cheaper, not dearer.
- **Risks.**
  - A list-construction path that Rakudo builds raw, but which this ADR does not list, would
    read as `IterationBuffer`. Its methods are the same set (§2 shows they already answer
    alike); only `nqp::what`-level identity would differ.
  - The audit of literal-list construction is the main implementation work, pinned by a
    `t/vm/` test with the §2 matrix that passes unchanged under Rakudo.

## 5. Rejected alternatives

- **Keep deriving the type from the wrapper (status quo).** It is wrong in four rows of §2 and
  cannot be fixed per wrapper: a `List` reads as either type depending on how its storage was
  made.
- **A per-handle tag instead of a per-node field.** Two handles over one node (an `Array` and
  the `$ib` bound into it) must agree on the type, and the handle rebind of ADR-12666 §9 makes
  a fresh handle from the node. The type therefore has to live on the node.
- **Keep the instance shape and fix `getattr` for it alone.** That still leaves two
  representations, and the `List <- IterationBuffer.new` row still loses the type once the
  instance's items move into the List's node.

## 6. Open questions

- `nqp::clone` of an `IterationBuffer` is an `IterationBuffer` in Rakudo, so the cloned node
  keeps the field. That is settled; it is listed here only so the implementation pins it.
- Whether any core path in mutsu builds a `List` through a literal-construction op for a value
  that Rakudo builds at run time (for example a constant-folded `.List`). The implementation
  audits this; a mismatch is fixed at that path, not by changing the default.
