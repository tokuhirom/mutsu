# ADR-20879: A parse-time BEGIN that changes a routine of its scope

- **Status**: Accepted as R1 (maintainer decision, 2026-12-10, [comment on #20880](https://github.com/tokuhirom/mutsu/pull/20880#issuecomment-7580022398))
- **Issue**: [#20879](https://github.com/tokuhirom/mutsu/issues/20879); carrier
  [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-20414 (A2 + B1), ADR-20786 (O1), ADR-17558 (§7.1),
  ADR-11827 (a routine has identity; `RoutineCell`)

## 1. Context

ADR-20414 removes the BEGIN-time prologue by modelling every shape a `BEGIN` can have, and
ADR-20786 (O1) makes the first unmodelled `BEGIN` of a unit hold every later one. One shape
left is a nested `BEGIN` that **changes** a routine of a scope around it:

```raku
sub wraps-plain {
    sub wp { 'p' }
    BEGIN &wp.wrap(-> { 'w' ~ callsame });
    wp()
}
sub changes-multi {
    proto sub ad(|) {*}
    multi sub ad(Int) { 'int' }
    BEGIN &ad.add_dispatchee(sub (Str $) { 'str' });
    ad('x') ~ ad(1)
}
say wraps-plain(), ' ', wraps-plain();     # rakudo and mutsu: wp wp
say changes-multi(), ' ', changes-multi(); # rakudo and mutsu: strint strint
```

mutsu gives rakudo's answer only because both BEGINs stay in the prologue
(`t/control/begin-prologue-inner-calls.t`, lines 163 and 171, the last kept BEGINs of that file).

How the two models differ:

- **rakudo.** A routine declaration has one static code object, made at compile time. A `BEGIN`
  changes that object. Each time the run enters the scope, it makes a closure clone of the
  object, and the clone carries the change. A `wrap` the *run* makes on one clone stays on that
  clone (`my $a = outer(1); $a.wrap(...)` leaves `outer(2)`'s clone alone; mutsu agrees).
- **mutsu, run time.** A scope routine has no static code object. The run registers the
  declaration afresh on each entry of its scope, with a new `RoutineCell` (ADR-11827). Wrap
  chains live in `DispatchState::wraps`, keyed by routine name, package and a callable-id ledger
  (`routine_wrap_key`). `add_dispatchee` adds registry rows under the proto's name, or grows the
  dispatcher's `RoutineCell` (`grow_captured_dispatcher`).
- **mutsu, parse time.** The loader installs the scope's routines for the `BEGIN`'s run only and
  takes them out again after it (#20646). A `BEGIN` that could keep one past its run (stores
  `&name`, hands it on, calls a method that is not a plain read) is refused: "it keeps a routine
  of its scope past its run". A change made on the installed copy would be lost when the copy is
  removed, or it would land, by name, on whatever the run registers later, which is correct only
  by accident.

The question: how does a change that a parse-time `BEGIN` makes to a scope routine reach the
routine the run uses?

## 2. Options

### R1. A scope routine gets a static prototype, made at parse time, that the run clones

Each routine declaration of a nested scope gets a **prototype** keyed by its declaration site,
like the `RoutinePrototype` that methods already have (`registry.method_value_prototypes`,
`RoutinePrototype { site, cell, wrappers }`). It holds the declaration's `RoutineCell`, its
wrap chain and the dispatchees added to it.

- When a parse-time `BEGIN` reaches a scope routine, the loader makes (or finds) the prototype
  for that site and installs a value of it. `wrap`, `add_dispatchee` and `does` on the value write
  the prototype.
- When the run registers the declaration on entering its scope, it starts from the site's
  prototype if one exists. The new value shares the composition and starts with the prototype's
  wrap chain and added dispatchees. A later run-time change to that value stays on that value,
  as on rakudo.
- A declaration no parse-time `BEGIN` touched has no prototype and runs exactly as today.

For:

- It is rakudo's model: one object per declaration, changed at BEGIN time, cloned per entry.
- It extends a mechanism mutsu already has (methods' `RoutinePrototype`, ADR-11827's cell). It
  is no new parallel path.
- It is sound by construction. Whatever the `BEGIN` does to the value lands in the prototype,
  so no list of "mutating methods" has to be complete. The refusal "it keeps a routine of its
  scope past its run" goes away for these routines: keeping one past the run keeps the
  prototype's value, which is the routine the run uses.
- It also removes the name-keyed wrap lookup's guess for this case ("if we can't tell, assume
  same" in `routine_wrap_key`): the chain belongs to the site, not to a name.

Against:

- It needs a declaration-site key for every scope routine that the compiler emits into the
  registration, so the run can find the prototype. Classes already have one
  (`lexical_class_site_key`). Routines need the same.
- The wrap chain moves, for prototype-backed routines, from the name-keyed table into the
  prototype. Both stores exist until every routine has a prototype. `unwrap` through a handle
  made at parse time must find the chain in the prototype.
- A `proto`'s added dispatchees must be reachable from the registry rows the run builds for the
  family. That means a per-site list read by multi dispatch, next to today's rows under the
  proto's name.

### R2. Record the changes and apply them again to the run's routine

The parse-time run records each change it makes to a scope routine (operation and argument
values: `wrap(&w)`, `add_dispatchee(&c)`, `does R`). When the run registers the declaration, it
applies the recorded changes to the new routine.

For:

- Smaller. No site key and no change to how the run registers a routine.

Against:

- It is a list of mutating operations, and it must be complete to be sound. `wrap`,
  `add_dispatchee`, `does`, a trait applied by hand, `set_name`, `nqp::bindattr` on `Code`,
  `.^mixin` and any routine of a module that does one of these would all have to be recorded.
  An operation the list misses is lost silently: a wrong answer on some programs only. AGENTS.md
  prefers a sound mechanism over one that is correct only under a complete analysis.
- A value kept past the run (a `WrapHandle`, `&wp` stored in a variable) refers to the
  parse-time copy, not to the routine the run uses. `$handle.restore` at run time unwraps
  nothing. The keep refusal must therefore stay, so the shape is still only partly modelled.
- Re-applying `wrap` at each entry of the scope runs it per entry. That is not rakudo's order
  (once, at BEGIN time), and a wrapper with side effects in its construction would show it.

### R3. Keep these BEGINs in the prologue

Nothing changes. ADR-20166 cannot close: the prologue, ADR-17558 §7.1, §7.20 and divergence C18
stay, which contradicts the accepted goal (ADR-20414).

## 3. Recommendation

**R1.** (Decision: R1 was accepted.) It is the model rakudo uses and the only option that is sound without a complete list of
mutating operations. Its cost is a site key for scope routines and moving the wrap chain of a
prototype-backed routine into its prototype. Both are steps toward retiring the name-keyed wrap
table, which is debt in its own right.

Implementation order:

1. A site key for a nested scope's `sub`, `proto` and `multi` declarations, emitted with the
   registration.
2. The prototype table for routines (generalize `RoutinePrototype` beyond methods). The
   parse-time loader installs a prototype's value for a nested `BEGIN`, and the run's
   registration starts from the prototype.
3. `wrap` on a prototype-backed value writes the prototype's chain. `add_dispatchee` writes its
   dispatchee list. The keep refusal is lifted for prototype-backed routines.
4. `t/control/begin-prologue-inner-calls.t` reaches 0 kept BEGINs, plus tests for a closure clone
   of a wrapped scope routine (rakudo: each clone is wrapped) and a run-time wrap of one clone
   (rakudo: only that clone).

## 4. Consequences

- A scope routine that a parse-time `BEGIN` reached is one object per declaration, as on rakudo.
  The ones no `BEGIN` reached are unchanged.
- The keep refusal in `compile_time_begin_keeps.rs` narrows to routines without a prototype, and
  goes away when every scope routine the loader installs has one.
- No entry in `docs/rakudo-divergences.md`. R1 removes a difference and does not add one.
