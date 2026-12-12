# ADR-20492: A custom Scalar descriptor hooks the store through the cell's write-mode byte

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21130#issuecomment-7644523074)
- **Amendment 1**: Accepted (2026-12-12; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21302#issuecomment-7649322707): corrected premises, the carrier, and the slices (§5)

## 1. Context

Trait::Traced traces `my $foo is traced = 0` by replacing the variable container's descriptor
(`lib/Traced/Variable.pm6`):

```raku
my Mu $descriptor := nqp::getattr($var, Scalar, '$!descriptor');
$descriptor := ContainerDescriptor.new: :$descriptor, :$variable, |%rest;
nqp::bindattr($var, Scalar, '$!descriptor', $descriptor);
```

Its own `ContainerDescriptor` class forwards `of`/`dynamic`/`default` to the original, answers
`next` with `self`, and renders the trace event from `assigned($result is raw)`. Traced
attributes do the same through `nqp::p6scalarfromdesc($descriptor)`. On rakudo 2026.11,
`t/04-variables.t` passes 32/32. On mutsu it passes 8/32: the trait applies, but no store ever
reaches the descriptor. (Its `@`/`%` tests go through `$container.^mixin: Container[...]` with a
`STORE` override. That is the aggregate rebless of ADR-20967, not this ADR.)

### 1.1 What rakudo does

The Scalar container spec's slow-path `store` (`src/Raku/bootstrap.c/BOOTSTRAP.nqp`,
`setup_scalar_contspec`) is the protocol:

1. no concrete descriptor → "Cannot assign to a readonly variable or a value";
2. a `Nil` value becomes `$desc.default`;
3. type check against `$desc.of` (`X::TypeCheck::Assignment`, `:symbol($desc.name)`), then a
   coercion if `of` is coercive;
4. bind `$!value`;
5. unless the descriptor's type is exactly `ContainerDescriptor`, `ContainerDescriptor::Untyped`
   or `ContainerDescriptor::IsolatedMatch`: call `$desc.assigned($cont)` (skipped for
   `UninitializedAttribute`), then replace the descriptor with `$desc.next`.

Step 5 is how rakudo's own auto-vivifying descriptors (`BindArrayPos`, `BindHashKey`, ...) bind a
fresh element on its first assignment. `store_unchecked` runs steps 4-5 only.

The hook fires on any store that reaches this code. Measured:

```raku
use nqp;
class D { has Mu $.d; method of { $!d.of }; method default { $!d.default };
          method dynamic { 0 }; method next { self }; method name { "x" };
          method assigned(Mu $r is raw) is raw { say "assigned $r"; $r } }
multi trait_mod:<is>(Variable $v, :$hooked!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, q|$!descriptor|, D.new(d => nqp::getattr($var, Scalar, q|$!descriptor|)));
}
my $w is hooked = 3; $w = 4;       # raku: "assigned 3", "assigned 4"
my $v;
nqp::bindattr($v.VAR, Scalar, q|$!descriptor|, D.new(d => nqp::getattr($v.VAR, Scalar, q|$!descriptor|)));
$v = 5;                             # raku: no "assigned" (also with `my Int $v`)
```

The second case shows that rakudo's compiled assignment does not always reach the slow-path
`store`. A descriptor bound at run time onto a plain lexical's container is not consulted by
later assignments to that lexical. This is an optimisation artefact (the assignment is lowered
against the declaration's known descriptor), not part of the protocol.

### 1.2 What mutsu has

- A Scalar container is a `ContainerCell` (`src/value/mod.rs:1214`): value mutex, published
  word, `readonly: AtomicU8` (a readonly *kind*, ADR-11142 §2.3, 0 when writable), name, flags.
  A writer checks the readonly byte before it calls `ContainerCell::store`
  (`src/value/container_lock.rs:400`), which only swaps the value. A variable's type constraint
  and default live with the binding (slot facts, `MetaNs::Type`/`VarDefault`), not with the cell.
- `nqp::getattr($scalar, Scalar, '$!descriptor')` answers `Nil`, and `bindattr` of it is
  inert. Arrays and hashes already have a *live view* descriptor (`src/runtime/nqp_descriptor.rs`,
  ADR-0121 D3): a prelude `ContainerDescriptor` whose `of`/`default` read the container's
  fields, and whose bind writes them back.
- `nqp::p6scalarfromdesc` is not implemented.

## 2. Options

### A. A "hooked" write mode in the cell's readonly byte (recommended)

The readonly byte becomes the cell's **write mode**: writable (0), one of the readonly kinds,
or a new **hooked** mode. In hooked mode, a side box on the cell holds the bound descriptor
object. Every writer already tests the byte before storing. A non-zero byte sends the store to
one slow function, `cell_store_slow`, which raises for a readonly kind and runs §1.1's protocol
for hooked mode, calling the descriptor's `default`, `of`, `name`, `assigned` and `next` as Raku
methods. `next` returning a standard descriptor (or the live view) clears the hook. Returning
another custom object (or `self`, as Trait::Traced does) keeps it.

- `getattr($scalar, Scalar, '$!descriptor')`: the bound object in hooked mode, else a live view
  like the aggregate one (its `of`/`default`/`name`/`dynamic` read the binding's facts).
- `bindattr($scalar, Scalar, '$!descriptor', $d)`: a live view (or a standard descriptor) writes
  its facts back as for aggregates. Any other object switches the cell to hooked mode.
- `nqp::p6scalarfromdesc($d)`: a fresh cell, hooked unless `$d` is standard.
- Pro: zero cost for every unhooked store (the byte is already tested), and no new store sites.
- Pro: **fails loud**. A writer that skips the byte test is already a readonly bug. A writer
  that tests it but forgets the slow function would raise "readonly" on a hooked cell, not
  silently skip the hook.
- Pro: one protocol implementation, reachable from stores, `cas` and atomic stores alike (each
  reads the descriptor as rakudo's does).
- Con: the readonly byte's readers that answer "is this readonly?" (reflection, the binder's
  `is rw` admission) must say "writable" for hooked mode. They have to be audited.
- Con: the JIT and the slot-frame fast paths must leave the trace for a non-zero byte. They
  already do for readonly, so the audit is the same.

### B. Compile-time only: a hooked variable gets slow store ops

The compiler, after a variable trait ran at BEGIN time, checks whether the declared container
got a custom descriptor, and emits slow store ops for that variable only.

- Pro: matches rakudo's observable behaviour exactly, including §1.1's run-time case (no hook).
- Con: misses everything not known at compile time: attributes (`p6scalarfromdesc` at
  composition), containers reached through `.VAR` on another path, a precompiled module whose
  trait ran in another process. Trait::Traced's attribute tests need the run-time case.
  Rejected.

### C. Turn the hooked container into an internal Proxy

`bindattr` of a custom descriptor replaces the cell's content with a mutsu-internal Proxy whose
`STORE` runs the protocol and whose `FETCH` returns the stored value. `.VAR.^name` is
special-cased to `Scalar`.

- Pro: every store site already routes a Proxy to Raku code; no write-mode audit.
- Con: every *read* of a hooked variable calls `FETCH`. A Proxy is visible to identity (`=:=`),
  to binding (`:=` passes the Proxy), to `.VAR` reflection and to decontainerisation. Each needs
  a special case to look like a Scalar, and each missed case is a silent divergence. Rejected.

## 3. Decision (proposed): option A

### 3.1 Divergence

mutsu runs the hook on **every** store into a hooked cell, including §1.1's second case, where
rakudo's lowered assignment skips it. The protocol says the descriptor is consulted. Copying the
artefact would mean modelling rakudo's optimiser. Recorded in `docs/rakudo-divergences.md` with
the repro above (raku: no "assigned"; mutsu: "assigned 5").

### 3.2 Threads

The side box is written only under the cell's mutex, and the mode byte is published after it, so
a reader that sees "hooked" sees the box. The protocol calls Raku code, so it runs outside the
cell's mutex. A concurrent store into a hooked cell from two threads can interleave the two
protocols, as on rakudo.

## 4. Implementation plan

1. **Write mode.** Rename the readonly byte to a write mode with a `Hooked` value, add the cell's
   side box (shared with ADR-19505 option C's slim-cell box if that lands first), and route every
   writer's non-zero branch through `cell_store_slow`. Audit the readers that ask "readonly?"
   and the JIT and slot-frame exits. No behaviour change yet: nothing sets `Hooked`.
2. **The descriptor ops.** The Scalar live-view descriptor for `getattr`; `bindattr` switching to
   hooked mode; `nqp::p6scalarfromdesc`; the protocol in `cell_store_slow` (default, type check
   with `X::TypeCheck::Assignment` naming `$desc.name`, coercion, store, `assigned`, `next`).
   Tests: a new `t/` file (path per `scripts/migrate-t-layout.py --where`) covering §1.1's trait
   case, a typed hooked variable rejecting a bad value with the descriptor's name, `Nil` reading
   the descriptor's `default`, `next` returning a standard descriptor clearing the hook, a hooked
   attribute via `p6scalarfromdesc`, and `cas` on a hooked cell. Divergence entry (§3.1).
3. **Verify on the module.** Trait::Traced `t/04-variables.t`: the `$` cases (1-8 and the typed
   ones) pass. The `@`/`%` cases wait on ADR-20967. `t/05-attributes.t` runs 0 tests on rakudo
   under RakuAST, so it has no baseline (#20492's table). File what the run exposes.

**Close condition for #20492:** slice 2 merged, and `t/04-variables.t`'s scalar cases match
rakudo. The aggregate cases are tracked by #20967.

## 5. Amendment 1 (Accepted, 2026-12-12): where the descriptor lives, and how a store reaches it

Option A stays the decision: a custom descriptor is a run-time property of the container, and one
protocol function runs it on every store. Two audits on `main` @ `a9a81770` found that §1.2 and
§2.A describe the code wrongly in three places. The carrier and the slices change because of that.

### 5.1 Corrected premises

1. **Writers do not test the byte.** The hot writers test the process-wide flags
   `readonly_cells_possible()` / `readonly_binding_cells_possible()` instead of the byte
   (`vm_check_read_only.rs`, `vm_call_light_sigilless.rs`, `vm_method_container_params.rs`,
   `vm_var_assign_local_get.rs`, `vm_hash_key_bind_assign.rs`, `readonly_reflection.rs`). The byte
   also has a non-zero writable code, `DECIDED_WRITABLE = 6` (ADR-11142 §2.3), and
   `readonly_kind()` decodes any unknown code to "writable". So with a new `Hooked` code, a writer
   that asks `readonly_kind()` stores straight past the hook. That is the silent failure §2.A said
   could not happen. (Audit by I1: #20492 comment 7648401102.)
2. **A plain lexical is not a cell.** A frame slot holds the value itself. A `ContainerCell`
   exists only after a promotion: a closure capture, `:=`, `state`, an element or attribute
   container handed out. `.VAR` on a variable answers a by-name reflection instance (class
   `Scalar`, `__mutsu_var_target` = the variable's name). In a trait handler, `Variable.var` is the
   same reflection plus the writeback relay (`lvalue_variable_var`). The `nqp::` layer also
   decontainerizes its operands. Measured: `nqp::getattr($x, Scalar, '$!descriptor')` sees a plain
   value for a plain `$x`, a closure-captured `$c`, and `@a[0]` alike (rakudo answers
   `ContainerDescriptor::Untyped` for all three). So for Trait::Traced's
   `nqp::bindattr($v.var, Scalar, '$!descriptor', $d)`, there is no container to put the hook on.
3. **A nested declaration gets a fresh container on each entry.** `my $z is traced = 7` inside a
   block or routine runs its trait once, at BEGIN time, over the declaration's static cell
   (ADR-0134 §5, ADR-20166). Each entry then starts a new container from the static cell's
   *value*. The identities match rakudo: one `trait` line, a new `.VAR.WHICH` per call. But rakudo's
   per-entry container is a clone of the static Scalar and shares its descriptor, and mutsu's copies
   only the value. Every Trait::Traced test declares its variable inside a block, so this is the
   module's case, not an edge case.

### 5.2 Corrected carrier: the cell's constraint record

The hook is not a readonly code. It is a field of the cell's constraint record:
`CellConstraint.hook`, the bound descriptor object. That record is already mutsu's
`$!descriptor`: it holds the `of`-type, the `where` clause and the name a type-check failure
reports.

- A hooked record is never trivial (`lookup_cell_constraint_unless_trivial`). So every writer that
  enforces a typed cell's `of` (`my Int $x` captured by a closure) sends the store to
  `coerce_container_cell_store`, which runs the protocol for a hooked cell. The writers that test
  `cell_metadata_possible()` see it too, because setting a hook sets that flag.
- So a store that skips the hook is a store that skips a typed cell's type check: an existing bug
  that a test with `my Int $x` exposes. That is the "fails loud" property §2.A wanted, on a
  predicate the writers actually use.
- A hooked cell stays writable: `readonly_kind()` still answers `None`. The readonly readers
  (reflection, the binder's `is rw` admission) need no audit, and `DECIDED_WRITABLE` is untouched.
- The protocol (§1.1 steps 2-5) runs inside the chokepoint. It binds the value before `assigned`
  runs, so the descriptor sees the new value, and the chokepoint's caller then stores the same value
  again, which changes nothing.
- The hook is a `Gc` edge: the cell's `Trace` visits it once the cell's `side_edges` flag is set.

Store-site classification under this carrier:

| Sites | Class | Hook |
| --- | --- | --- |
| The 21 call sites of `coerce_container_cell_store` (`vm_var_assign_*`, `vm_misc_*`, `vm_exec_dispatch`, `vm_hash_key_bind_assign`, `incdec_rw_sub`, `lvalue_container_return`, `trir/outers`, ...) | checked assignment | runs |
| `vm_cell_scalar_store` (the cell fast lane) | checked inline: stores directly only when `readonly_kind()` is `None` and the constraint is trivial | runs (a hooked constraint is not trivial) |
| `vm_jit_tier_b*`, `vm_loop_kernel_*`, `vm_kernel_compile`, `vm_method_kernel_run` | Cranelift stores into the frame's word array and the kernel context. A `ContainerRef` operand falls to the interpreter shim | not a cell store |
| Var-trait writeback, seed/restore, `our` table, bind/rebind, delete, env mirror, element/attribute share | replaces a binding or initializes a container; not an assignment | none, as on rakudo (`:=` does not consult the descriptor) |

### 5.3 Container identity (new slice)

A store can reach a hook only if the descriptor ops and the declaration agree on one cell:

1. A declaration that applies a user variable trait (`applies_user_trait`, known when the
   declaration is parsed) is always celled: its slot holds its `ContainerRef` from the start.
2. `Variable.var` in the handler answers that cell, not the by-name reflection.
3. `nqp::getattr` / `nqp::bindattr` of `'$!descriptor'` take their first operand as a container,
   as `nqp::iscont` already does (`compiler/nqp_container_test.rs`). A celled operand reaches the op
   as its `ContainerRef`.

A run-time `nqp::bindattr($v.VAR, ...)` on a plain lexical (§1.1's second case) then has no cell
to hook, and the store is not hooked. rakudo does not hook that case either. So **§3.1's
divergence goes away**: mutsu matches rakudo in both of §1.1's cases, without modelling rakudo's
optimiser.

### 5.4 Per-entry descriptor (new slice)

When a celled declaration starts from its static cell, it copies the cell's descriptor facts (the
hook, the constraint, `is default`) into the fresh cell. That is rakudo's clone of the static
Scalar, for the descriptor. The value copy stays as it is.

### 5.5 Revised plan

1. **Store side** (branch `refactor/20492-hooked-write-mode` @ `71733e68`, not yet in a PR):
   `CellConstraint.hook`, `cell_store_descriptor_hook` reached from `coerce_container_cell_store`,
   and the getattr view / bindattr switch for a `ContainerRef` operand. Unit tests cover the
   carrier.
2. **Container identity** (§5.3), with the `t/` tests of §4 step 2 that a mainline variable can
   exercise: §1.1's trait case, a typed hooked variable rejecting a bad value with the descriptor's
   name, `Nil` reading `default`, `next` returning a standard descriptor clearing the hook, and §1.1's
   run-time case staying unhooked.
3. **Per-entry descriptor** (§5.4), then `nqp::p6scalarfromdesc`, then §4 step 3 (Trait::Traced
   `t/04-variables.t`).

**Close condition for #20492** (replacing §4's): slice 3 merged, and `t/04-variables.t`'s scalar
cases match rakudo.
