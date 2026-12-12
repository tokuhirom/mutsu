# ADR-21056: A module unit's BEGINs run at its parse

- **Status**: Accepted (M1) (maintainer decision, 2026-12-11, [comment on #21057](https://github.com/tokuhirom/mutsu/pull/21057#issuecomment-7636143223))
- **Issue**: [#21056](https://github.com/tokuhirom/mutsu/issues/21056); carrier
  [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-17558 (§7.1, the transitional rule; slice 5, parse-time `BEGIN`),
  ADR-20414 (A2+B1: a parse-time `BEGIN`'s reach, packages composed at parse time),
  ADR-0134 (the BEGIN-time prologue), ADR-18012 (a precompiled module replays recorded
  BEGIN-time state; amendment S1)

## 1. Context

ADR-17558 slice 5 and ADR-20414 run a closed `BEGIN` when the parser reaches it. That covers the
program's unit, an `EVAL` unit and a `Str.AST` unit. A module's own compile is not covered:
`run_parse_time_begin` returns `NotTaken` for `ParseKind::Module`. So a module's `BEGIN` stays in
the module's prologue, and by ADR-17558 §7.1 so does every compile-time effect after it, a `use`
included. The module's own parse is already a loader parse (ADR-17558: its `use`s load as the
parser reaches them; ADR-20414 B1 composes its packages at parse time). Only its `BEGIN`s are
left out.

There are two consequences:

- **Order.** A `use` after a declined `BEGIN` loads in the prologue, so a slang it brings is
  activated by the separate activation interpreter instead of the parse (the shape #20166 retires
  for the program).
- **Run count.** The prologue runs on every load of the module, so a `BEGIN` runs on every load.
  On rakudo it ran once, when the module was precompiled: a warm load deserializes the state it
  left and runs no `BEGIN` code. ADR-18012 S1 closes that gap only for value-position `BEGIN`s
  whose body passes its allow-list. The prologue-lifted ones are outside S1 and keep running.

```raku
unit module MB;                                  # lib/MB.rakumod
my $x;
BEGIN { note "MB begin"; $x = 42 }
sub get-x is export { $x }
```

`use MB; say get-x` prints `MB begin` once on rakudo (first run) and on every run on mutsu.

The program-only reach is encoded in 35 `is_program_parse()` tests across 8 files:

- the unit's plain variables as parse-time copies, and the values handed back for the prologue
  to write (ADR-17558 §7.17);
- the unit package and package bodies (`program_nested`);
- the scope routines, families and tokens of the enclosing scopes;
- the stubs of a statically named `require`, and the lexical classes the parse composed.

## 2. Options

### M1. A module unit is a program-like unit for parse-time `BEGIN`

`run_parse_time_begin` takes `ParseKind::Module` as it takes `Program`. Each `is_program_parse()`
site is reviewed and, where the reach transfers, asks "the unit's own parse" (program or module)
instead. That covers the unit's variables, package bodies (a module's top level is usually a
`unit module` body), scope routines and families, and composed lexical classes. A site whose
reach does not transfer, such as the program mainline's run (`run_program_mainline`), stays
program-only.

A `BEGIN` that ran at the module's parse leaves its ran mark in the tree, as for the program: the
replay writes the values it left as the variables' static values (ADR-0134). For precompilation,
a module entry records those static values. A value the entry cannot serialize makes the entry
uncacheable, as ADR-18012 §2.3's fallback does today. Then every load compiles the module, and
the `BEGIN` runs at each of those parses: the same run count as today, never fewer than are
correct. On a hit, the `BEGIN` does not run, as on rakudo.

For:

- It is rakudo's model: a module's `BEGIN` runs once, at its compile, in source order with its
  `use`s.
- It reuses the analysis, copies and replay that the program already has. A module is the same
  kind of unit, with no new mechanism.
- It removes the largest bucket of declined `BEGIN`s and the prologue fallback for a module's
  later `use`s. That is what retiring the activation interpreter needs for modules, as #20166
  needs it for the program.
- The run count falls to rakudo's wherever the state serializes. ADR-18012 S1 could then shrink
  to value-position `BEGIN`s the parse cannot take.

Against:

- 35 sites must be reviewed one by one. A site that is generalized wrongly makes a module's
  `BEGIN` see the wrong unit (the importer's instead of its own). The parse-time loader already
  separates units for `use` (#7797 grants, `UNIT_PACKAGE`), but each `BEGIN` site has to be
  checked.
- A module that is loaded both precompiled and from source must leave the same state either way.
  The static values in the entry make the hit match the miss by construction. A value that does
  not serialize disables caching for that module, which costs time but never correctness.
- Side effects outside the unit (output, files) happen once per compile, not per load. That is
  rakudo's behaviour, but it is a visible change for mutsu users.

### M2. Keep a module's `BEGIN`s in its prologue

The bucket is closed as out of scope: #20166's close condition concerns the program only.
ADR-18012 S1 stays the way a module's `BEGIN` runs fewer times.

For:

- No change, and no risk to module loading.

Against:

- A module's `use` after a `BEGIN` keeps loading in the prologue, so the activation interpreter
  cannot be retired for modules.
- The run count stays per load for every `BEGIN` S1 cannot take: a `BEGIN` with output, with a
  closure, or with a declaration.
- Program and module units keep two models for the same phaser.

## 3. Recommendation

**M1.** It completes ADR-17558 slice 5 for the remaining unit kind with the mechanism already
built for the program. Its risk is per-site and testable, and its precompilation story falls
back to today's behaviour rather than to a wrong one.

Implementation order:

1. `ParseKind::Module` passes `run_parse_time_begin`'s first gate for a `BEGIN` at the module's
   top level or in its `unit` package body. The unit-variable sites are generalized (§7.17 copies
   and the handed-back values).
2. The remaining `is_program_parse()` sites, one family per slice: scope routines and families,
   lexical classes, `require` stubs.
3. Precompilation: the entry records the ran `BEGIN`s' static values. An unserializable value
   makes the entry uncacheable (ADR-18012 §2.3).
4. Tests: each slice's `t/` module fixtures under `t/lib`, run from source and from a warm cache,
   with the `BEGIN`'s run count checked on both.

## 4. Consequences

- A module's closed `BEGIN` runs once per compile, in source order with the module's `use`s, as
  on rakudo. A later `use` of a slang loads at the parse.
- A `BEGIN` the analysis refuses keeps today's behaviour (the prologue, every load).
- The precompiled entry of a module carries the values its parse-time `BEGIN`s left.

## 5. Open questions

- Whether the precomp format can carry every value a plain unit variable holds after a closed
  `BEGIN` (strings, numbers, lists, hashes, type objects). A closure or an object instance most
  likely makes the entry uncacheable at first.
- Whether a module's `BEGIN` should see the importer's dynamic variables (`$*FOO`) at its parse,
  as rakudo's compile does. The closedness analysis refuses dynamics today, so this is deferred.

## Amendment 2026-12-12: a BEGIN whose effects the entry cannot record runs again on a hit

- **Status**: Accepted (maintainer decision, 2026-12-12, [comment on #21157](https://github.com/tokuhirom/mutsu/pull/21157#issuecomment-7644727436)).

### A1. Context

§3 step 3 records the static values a parse-time `BEGIN` left in the unit's variables. Slice 1
(#21097) and step 2 (#21156) already do that: the replay, a `BEGIN` of bindings to literal
containers, is part of the cached tree, and a value the codec refuses makes the entry
uncacheable. What the entry cannot record is a `BEGIN`'s other effects: a stash binding
(`OUR::<&f> := &f`), a metamodel call (`Text::CSV.^add_method`, in `modules/Text-CSV`), an object
a constructor registers in a class-level table (`HTTP::Status.new: ...`, in
`modules/HTTP-Status`), a call into a routine with its own effects. A cache hit replays no such
effect. So today `module_begin_effects` lets only a `BEGIN` whose body is plain variable writes
and output run at the module's parse; every other one waits for the prologue, on a miss as on a
hit. Its later `use`s then load in the prologue too (§1, "Order"), which is the shape this ADR
retires.

Recording each such effect is ADR-18012 §2.2-3 (registry deltas, its slice S3): one typed record
per kind of effect, with a replay for each. Most kinds are not designed yet.

### A2. Decision

A closed module `BEGIN` runs at the module's parse whatever its effects. The analysis
(`module_begin_effects`) no longer decides *whether* the `BEGIN` runs at the parse. It decides
*what a hit does*:

- **Replay-safe** (its effects are all in the unit's variables, as the allow-list checks today):
  the tree holds its replay, as now. A hit replays the values and runs no `BEGIN` code.
- **Replay-unsafe** (any other effect): the tree holds a node with both forms: the `BEGIN` as
  written, and, in this process only, the replay of its parse-time run. The replay is not
  serialized. A compile in the process whose parse ran it emits the replay. The phaser does not
  run a second time, and that compile is not written to the bytecode cache. A compile from the
  cached AST has no replay. It emits the `BEGIN` as written, which the prologue runs on that
  load, as it does today for every declined `BEGIN`.

This is ADR-18012 §2.3's replay-unsafe fallback at the grain of one `BEGIN` (as its S1
amendment does for a value-position `BEGIN`). An effect the entry cannot record costs a run per
load, never a missing effect.

The run count per load does not change for any `BEGIN`: a replay-unsafe one runs once on every
load, at the parse on a miss and in the prologue on a hit. The order does change on a miss: the
`BEGIN` runs in source order with the module's `use`s, and a later `use` or `BEGIN` is no longer
held in the prologue behind it. A hit has no parse, so it has no order to keep.

A replay-unsafe `BEGIN` stops being one when ADR-18012 S3 records its kind of effect.

### A3. Consequences

- The `module_begin_effects` gate in `run_parse_time_begin` goes. The `BEGIN`s it held back
  run at the parse and stop holding later statements in the prologue.
- The miss that ran a replay-unsafe `BEGIN` caches the module's AST but not its bytecode. The
  next load compiles from the cached AST and writes the bytecode. Later loads are full hits.
- `prologue_effects` does not count the two-form node as an effect at the parse, as it does not
  count `Stmt::BeginRan`.
- The prologue lifts the node as it lifts a `BEGIN` (ADR-0134).

### A4. Alternative

Make the whole entry uncacheable when a replay-unsafe `BEGIN` ran, as §2 does for an
unserializable value. Every load would then parse and compile the module. That is a large
regression for modules such as `Text::CSV`, whose `BEGIN` calls `^add_method` and whose entry is
cached today. Rejected.
