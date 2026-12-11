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
