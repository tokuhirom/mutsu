# ADR-20786: A parse-time BEGIN does not overtake a BEGIN kept in the prologue

- **Status**: Accepted as O1 (maintainer decision, 2026-12-09, [comment on #20787](https://github.com/tokuhirom/mutsu/pull/20787#issuecomment-7567170556))
- **Issue**: [#20786](https://github.com/tokuhirom/mutsu/issues/20786); carrier
  [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-17558 (§7.1, §7.6, §7.12), ADR-20414 (A2 + B1; A3 not taken),
  ADR-0134 (the BEGIN-time prologue)

## Context

ADR-17558 §7.1 is a transitional rule: once one `BEGIN` of the unit stays in the BEGIN-time
prologue, every later compile-time effect stays there too, every later `BEGIN` included. The
prologue then runs them in source order after the parse. ADR-20414 removes the prologue by
modelling every shape a `BEGIN` can have (A2 + B1). It did not take A3, under which a kept
`BEGIN` would hold nothing back and later effects would run ahead of it in an order of mutsu's
own.

The rule makes one unmodelled shape hide everything after it. In
`t/control/begin-prologue-inner-calls.t` the first nested `BEGIN` called a scope's `multi`, which
the loader did not model, and the other 35 nested BEGINs of the file were kept behind it ("a
prologue effect precedes it" under `MUTSU_TRACE=begin`). Whether any of them would run at parse
time could not be measured without first modelling the first one.

The question is whether a later `BEGIN` the loader can run should run at parse time ahead of an
earlier kept one, when running it first cannot be observed.

## Options

### O1. No overtaking (the current rule)

A kept `BEGIN` keeps holding every later one until the shape that keeps it is modelled. Progress
on ADR-20166 comes only from modelling shapes, in source order of the files that need them.

- For: no new mechanism, and no order of mutsu's own. The order is rakudo's for every `BEGIN`
  that runs at parse time, and the prologue's source order for the rest.
- For: the rule disappears with the prologue (ADR-20414's end state), so nothing transitional is
  built.
- Against: the `MUTSU_TRACE=begin` count does not show which later BEGINs are ready, and a slang
  `use` after a kept `BEGIN` still loads in the prologue.

### O2. Overtake when a static effect analysis proves the two commute

A later `BEGIN` the loader would run runs at parse time ahead of a kept one when an analysis shows
that neither can observe the other: their read and write sets (unit pad, scope copies, stashes,
dynamic variables, routine and type registries) are disjoint, and neither can perform an external
effect (I/O, `srand`, environment, process state), through the routines either calls,
transitively.

- For: unlocks every independent `BEGIN` now, and measures the remaining work per `BEGIN`.
- Against: the kept `BEGIN` is kept because the loader could not analyse it, so its write set
  is the part that is unknown. The analysis must be complete to be sound. A missed effect
  reorders two observable actions, a wrong answer that only shows on some programs. AGENTS.md's
  design judgment prefers a sound mechanism over an optimization that is correct only under a
  complete static analysis.
- Against: it is close to A3, which ADR-20414 did not take, and it is deleted again when the
  prologue goes.

### O3. Overtake only for a narrow, syntactically effect-free class

A later `BEGIN` overtakes only when its body is assignments of literals or of pure core operators
to variables the kept `BEGIN` does not name, calling no routine.

- For: easy to check, and sound for that class.
- Against: the kept `BEGIN` may still reach the same variable through a routine it calls or an
  `EVAL`, so even this class needs the kept one's reach, which is what is unknown. Few real
  BEGINs fall in the class. The ones in `begin-prologue-inner-calls.t` all call routines.

## Decision

**O1.** A parse-time `BEGIN` does not overtake one kept in the prologue. A kept `BEGIN` is
removed by modelling its shape. A file whose first kept `BEGIN` hides later ones is worked from
its first kept `BEGIN` on: the trace names that `BEGIN` and its reason. Each slice that models a
shape shows the next one.

## Consequences

- §7.1 stays as it is until ADR-20414's end state deletes it. Nothing is added to
  `docs/rakudo-divergences.md`.
- The work order for ADR-20166 stays "first kept `BEGIN` of each file", as the status notes on
  #20166 already follow.
- If the maintainer prefers O2, it needs its own design of the effect analysis (what counts as
  an external effect, how a called routine's effects are summarized) before any code.
