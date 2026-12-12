# ADR-20492: A custom Scalar descriptor hooks the store through the cell's write-mode byte

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21130#issuecomment-7644523074)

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
