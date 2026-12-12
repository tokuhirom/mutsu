# ADR-20967: `does` on an Array or Hash reblesses the shared node

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21113#issuecomment-7644523289)

## 1. Context

In Rakudo, `@a does R` reblesses the `Array` object itself. Every holder of that object sees the
role, whichever variable `does` was applied through:

```raku
role Q { has $.n is rw = 1; method q { 42 } }
my @c = 1; my $s = @c;
sub f(@a) { @a does Q }
f(@c); say $s.^name, " ", @c.^name;
my $x = [1,2]; my $y = $x; $x does Q; say $y.^name;
@c.push(5); say $s.^name, " ", $s;
```

| line | raku 2026.11 | mutsu `main` @ `2238f90e` |
| --- | --- | --- |
| `$s.^name, @c.^name` after `f(@c)` | `Array+{Q} Array+{Q}` | `Array Array+{Q}` |
| `$y.^name` after `$x does Q` | `Array+{Q}` | `Array` |
| `$s.^name, $s` after `@c.push(5)` | `Array+{Q} [1 5]` | `Array [1 5]` |

The last row shows the problem precisely: `$s` and `@c` already share one node (the push reaches
both), yet only `@c` has the role. The cases mutsu gets right agree with Rakudo for a different
reason:

| case | raku | mutsu | why mutsu agrees |
| --- | --- | --- | --- |
| `my @d = @c` (assignment copy) | `Array` | `Array` | a new node |
| `@c.clone` | `Array+{Q}` | `Array+{Q}` | the clone copies the `Mixin` wrapper |
| `my %g := %h; %h does Q; %g.^name` | `Hash+{Q}` | `Hash+{Q}` | `%g` and `%h` are one binding |
| `(1,2)` bound to `@l`, `@l does Q` | `List+{Q}` | `List+{Q}` | the variable's own binding |

### 1.1 How mutsu does it today

`exec_does_var_op` (`src/vm/vm_mixin_does_var.rs`) calls `vm_does_values`, which builds a new
`Value::Mixin(Arc<Value>, Gc<MixinOverrides>)` around the array or hash value. The op then
rebinds *the variable it was applied through* to that wrapper: its env entry, its baked local
slot, and, for `@!a`/`%!h`, the attribute cell (#16014). The node (`Gc<ArrayData>` /
`Gc<HashData>`, `src/value/mod.rs`) is unchanged, so every other value that holds the same node
still sees a plain `Array`/`Hash`.

A caller's variable reached through an `is raw`, sigilless or `@`/`%` parameter gets the role only
through the by-name writeback (`apply_pending_rw_writeback`). On `main` @ `0ef34466` that is the
largest cluster of baked writeback drains left under ADR-19693: about 25 of the 97 counted over
`t/` (#19693, P31 re-count), in `proto-body-writeback-through-parent-tier.t` (10),
`does-mixin-reaches-caller-aggregate-variable.t` (7), `sigilless-param-binds-caller-aggregate-node.t`,
`iteration-buffer-subclass-vmarray.t` and `mixin-class-keeps-lexical-class-constraint.t`.

### 1.2 The precedents

- **Instances** (ADR-14144): an `Instance` shares its attribute cell, and
  `does_rebless_instance` retags that cell, so every holder sees the role.
- **Routines** (ADR-11827): a routine has a shared, lock-protected *composition cell*
  (`src/value/routine_cell.rs`: an `AtomicBool` "composed" flag plus
  `RwLock<Option<Gc<MixinOverrides>>>`). `does` composes onto the cell's current overrides and
  stores the result back. Every place that treats a routine as a method receiver or a role-check
  subject (dispatch, `.does`, `~~ Role`, `.^name`, `.WHAT`) *views* a Sub whose cell holds a
  composition as `Mixin(inner Sub, cell overrides)`, so the existing Mixin dispatch code serves it
  unchanged.
- **Value types** (ADR-14144): they have no identity in mutsu (NaN-boxed immediates), so `does`
  writes the `Mixin` back through the argument's source container, and the copy case is a
  documented divergence.

Arrays and hashes have identity: one `Gc` node that every holder shares and that element writes
mutate in place. They are the instance/routine case, not the value-type case. Only the place to
put the composition is missing.

## 2. Options

### A. A composition slot on the aggregate node (recommended)

`ArrayData` and `HashData` gain one field, `composition: Option<Gc<MixinOverrides>>`: 8 bytes,
pointer niche. `ArrayData` grows from 224 to 232 bytes (the size pin in `src/value/which_id.rs`
moves with it). `does` on a value whose node is an Array/Hash composes onto the node's current
composition and stores it back into the node. Readers view such a node the way ADR-11827 §2.2
views a composed routine.

- Pro: matches Rakudo for every holder (`$s`, `$y`, a caller's variable, an attribute, a
  captured closure variable) with no per-variable bookkeeping.
- Pro: removes the ~25 baked writeback drains, and the `@!a`/`%!h` attribute-cell publish of
  #16014, because the node is already what the caller holds.
- Pro: the same model as instances and routines, so the code paths that already handle a
  `Mixin` serve it through a view and are not duplicated.
- Pro: the field travels with internal copy-on-write clones of the node, the way `default`,
  `shape` and `descriptor_name` already do. Those clones represent the same Raku object.
- Con: every Raku-level copy that builds a new node must start with `composition: None`
  (assignment, `.List`, `.Array`, slices). `.clone` must copy it. The copy constructors have to be
  audited, which is slice 1's inventory.
- Con: a node shared between Raku threads now has one more field written after creation. See §3.4.

### B. A side table keyed by node identity

A global `WhichId → Gc<MixinOverrides>` map, consulted when an Array/Hash is dispatched on.

- Pro: no change to `ArrayData`/`HashData`.
- Con: a lookup on every aggregate method dispatch, `.^name` and smartmatch, or a flag bit on the
  node to skip it, which brings back option A's field anyway.
- Con: entries outlive their nodes unless the collector clears them, and side tables keyed by
  identity broke on copy-on-write rebuilds before (the `ShapedArrayIds` and `__mutsu_initialized_index`
  history in `ArrayData`'s field comments). Rejected.

### C. Keep the wrapper and widen the writeback

Keep `Value::Mixin` around the aggregate, and make `does` find and rebind more holders: the
argument sources (as ADR-14144 does for value types), the captured cells, the attribute cells.

- Pro: no representation change.
- Con: it can never reach every holder. A `$s = @c` copy of the reference made before the call
  has no source container. The writeback drains stay, against ADR-19693's direction.
- Con: an ADR-14144-style divergence would have to be documented for a case Rakudo specifies
  plainly. Rejected.

### D. Leave it and document the divergence

- Pro: no work.
- Con: a wrong answer on a plain program, and the ~25 drains stay. Rejected.

## 3. Decision (proposed): option A

### 3.1 The slot

`ArrayData` and `HashData` carry `composition: Option<Gc<MixinOverrides>>`. `None` means a plain
`Array`/`Hash`/`List`/... of the node's declared kind. It is part of the node, like `default`, so:

- internal clones of the node (copy-on-write, `Gc` rebuilds, the native-backing refresh) keep it;
- a Raku-level copy that creates a new object clears it: list assignment into a fresh container,
  the coercions that return a new object (`.Array` of a List, `.List` of an Array, `.Hash` of a
  Map), slices, `.reverse` and the like;
- `.clone` keeps the composition, with a fresh copy of the overrides node, so role attributes
  are not shared between the original and the clone (Rakudo clones the object's attributes).
  This matches ADR-11827 §2.3.

### 3.2 `does` writes the slot

`does` whose left side is an Array/Hash node (a variable, a `$` scalar holding one, a parameter,
an element, an attribute) composes the role onto the node's current composition (or onto a
fresh overrides node when there is none) and stores the result in the node. It returns the same
aggregate value. It does **not** rebind the variable, so `exec_does_var_op`'s env/slot/attribute
stores become no-ops for aggregates, and the writeback has nothing to drain for them.

Successive `does` accumulate on one overrides node (`Array+{Q}+{R}`), and role attribute state
lives on that node, so a role attribute written through `$s` is read through `@c`.

### 3.3 Readers view a composed node as a `Mixin`

At the points ADR-11827 §2.2 lists (method dispatch, `.does`, `~~ Role`, `.^name`, `.WHAT`,
`.^mro`/`.^roles`), an Array/Hash value whose node has a composition is viewed as
`Mixin(inner aggregate, composition)`. The view is built where the receiver is classified, so the
existing Mixin dispatch code (role methods first, then the aggregate's own methods through the
inner value) serves it unchanged. An uncomposed node pays one null check.

`but` is unchanged in meaning: it builds a new object in Rakudo too. Slice 3 makes `@a but R`
build a fresh node with the composition set instead of a `Mixin` wrapper, so that one
representation is left.

### 3.4 Threads

A node can be shared between Raku threads (ADR-12814, ADR-18637). The composition is written
through the same mutable-node path an element store uses, so it follows the node's existing
regime: under the node's lock when the node is shared and contended (`CellEdit`), plain
otherwise. A program that runs `does` on an array while another thread reads it without
synchronization races as it would on Rakudo. Nothing the program cannot see becomes unsafe: the
field is a single pointer-sized `Option<Gc>`, never torn under that path, and the collector traces
it as a normal edge of the node (it is a node field, not a shared cell like ADR-11827's, so no
conservative-root exception is needed).

### 3.5 Divergences

None intended. Rakudo's behaviour here is plain object identity, which mutsu's aggregate nodes
already model.

## 4. Implementation plan

1. **Inventory and the field.** List every constructor and copy site of `ArrayData`/`HashData`
   and classify it: same-object clone (keeps the slot) or new object (clears it). Add the field
   with `None` everywhere; adjust the size pin. No behaviour change. Tests: none beyond the size
   pin.
2. **`does` and the readers.** `vm_does_values` / `exec_does_var_op` / `exec_does_op` write the
   slot for aggregate nodes; the receiver classification, `.^name`, `.WHAT`, `.does` and smartmatch
   view a composed node as a `Mixin`; `.clone` copies with fresh overrides. Delete the
   aggregate branch of the `@!a`/`%!h` attribute publish (#16014) and the aggregate cases of the
   by-name writeback once their tests pass without it. Tests: a new
   `does-reblesses-shared-aggregate-node.t` (path from `scripts/migrate-t-layout.py --where`)
   covering §1's table, a `$` scalar holder, a caller through `@`/`%`/`is raw`/sigilless
   parameters, a proto, a captured closure variable, an attribute, role attribute state shared
   between holders, `.clone` independence, and the assignment/coercion copies staying plain. The
   five files in §1.1 must stay green with the drains gone; re-count the drains as P31 did.
3. **`but` on an aggregate** builds a fresh node with the composition set, and the last
   `Value::Mixin`-over-aggregate producers go. Tests: `@a but R` / `%h but R` identity and
   `.^name`.
4. **Thread pin.** A focused test that `does` on a shared array before `start` is seen by the
   workers, and that concurrent readers of a composed array keep working (no assertion on a race).

Each slice is one PR; slice 2 is the behaviour change. Roast to watch: `S14-roles/mixin*.t`,
`S14-roles/anonymous.t`, `S12-attributes/*`, `S32-array/*`, `S32-hash/*`.

## 5. Risks

- A copy site classified wrongly leaks a role into a new object (or drops it from a clone).
  Slice 1's inventory and slice 2's copy tests are the guard.
- Code that pattern-matches `ValueView::Array`/`Hash` directly and never classifies the receiver
  will not see the role. Only dispatch-like readers need the view; a plain element read does not.
- `.WHICH` and `===` must not change on `does`: the node keeps its `which_id`.

## 6. Close condition for #20967

§1's repro prints Rakudo's output, slice 2's test is green, and the aggregate `does` cases no
longer appear among the baked writeback drains in a P31-style re-count.
