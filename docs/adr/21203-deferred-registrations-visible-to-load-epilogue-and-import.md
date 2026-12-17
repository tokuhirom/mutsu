# ADR-21203: Deferred routine registrations are visible by name to the module-load epilogue and to import

- **Status**: Accepted (2026-12-12; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21205#issuecomment-7647388317)
- **Date**: 2026-12-12
- **Carrier issue**: [#21203](https://github.com/tokuhirom/mutsu/issues/21203) (sub-issue of
  #19845)
- **Amends**: [ADR-19845](19845-deferred-unit-routine-registration.md) §3.1 (the pending layer
  and its accessors), §3.2 (which declarations defer) and §4 (slice plan). It does not change
  ADR-19845's decision, which is to register a cache-served unit's routines on first lookup by
  the same registration code.

## 1. Context

ADR-19845 (Accepted, option C) defers each routine registration of a unit served from the
precompilation cache. A `RegisterSub` op pushes a pending entry; the routine is materialized by
running the ordinary registration code when its name is first used. §3.1 enforces this through
`FunctionTable`'s accessors: `get(key)` materializes the key, `iter_all()` materializes
everything, and removing the `Deref` makes every raw access a compile error. Slice 1 removed
the `Deref` (#21191).

Starting slice 2 turned up two facts that §3.1 did not account for. With them, the plan as
written saves close to nothing on the workload it targets.

### 1.1 The `use` enumerates the table before it returns

`load_module_inner` runs an epilogue right after the module mainline, inside the same `use`.
The epilogue enumerates the whole function table about eight times
(`src/runtime/run_modules.rs` around 1343-1418 and 2016-2060):

| pass | what it enumerates for |
| --- | --- |
| `fn_key_snapshot` + `invalidate_fn_resolution_since` (twice) | key diff, to evict the base-name index |
| `func_keys_before` diff (`runtime_module.rs` 812, `run_modules.rs` 860) | keys this load registered, recorded into `world.module_registered_functions` |
| `hide_toplevel_global_routines` / `restore_…` | the loader's package-less (`GLOBAL::`) routines |
| `promote_exported_main_to_global` | a module's `Pkg::MAIN` family |
| `seclude_private_toplevel_routines` | package-less top-level routines (`toplevel_global_routine_name`) |
| `scope_unit_multi_families` | package-less multi families (`GLOBAL::<base>/<sig>`) |
| `remember_own_families` (two `iter_all`) | package-less families, diffed against `functions_before_body` |

After that, `import_module` (`runtime_module_exports.rs` 963) reads each exported family with
`family_keys` + `get`. It then copies the candidates' `Arc<FunctionDef>` under the importer's
keys (`rebase_family_entries`, `import_multi_candidate_merged`), or into the ADR-8751 lexical
import capture. For `use Test` that touches all 73 exports.

Under §3.1, "every enumeration materializes everything" therefore materializes every deferred
routine before `use Test` returns.

### 1.2 Materialization needs `&mut Interpreter`; the accessors are `&self`

Registration runs through `loan_env_for` and writes env, module and dispatch state.
`FunctionTable::get` and `iter_all` take `&self`. About 190 sites reach them through
`self.routines()`, a read guard, many of them from `&self` methods. So the accessor cannot run
registration, and "`get` materializes" cannot be implemented inside `get`.

### 1.3 Measurement

Callgrind, `--profile profiling`, warm cache (second run after a build), `mutsu -e 'use Test'`,
main at `68612aaf`:

| item | Ir (inclusive) |
| --- | ---: |
| whole run | 25.5M |
| `exec_register_sub_op_in_registry` | 5.84M |
| of which `register_sub_decl_with_metadata` | 2.51M |
| of which `register_exported_sub_inner` | 1.72M |
| `import_module` | 1.10M |
| epilogue passes listed above, together | ~0.6M |

## 2. Decision

### 2.1 Where materialization happens: `&mut` choke points, with debug assertions in the accessors

- **The pending layer lives inside `FunctionTable`**, behind the same copy-on-write `Arc` as
  the map. A scope snapshot and restore therefore saves and restores pending entries with the
  map. Pushing or materializing an entry renews the version stamp, as any write does.
- **Pending entries are indexed by base name** (`function_key_base_name`), and each records
  its qualified name and the plan flags §2.2 tests.
- **`Interpreter::materialize_pending(base)`** runs the deferred registrations for one base
  name, by the ordinary registration code, in the context the entry captured. It is called
  where name resolution first sees a base name with `&mut self`:
  - `fn_keys_for_base`;
  - `fn_base_name_registered`;
  - `resolve_code_var` (`&name`);
  - the multi-candidate probes of the call path.

  On the `CallFunc` path these run before any `&self` `get` of the name (verified by reading
  `exec_call_func_op_inner`).
- **`Interpreter::materialize_all_pending()`** runs before every whole-table read that needs
  definitions. That covers `iter_all`/`values_all` users, `MY::`/stash enumeration and
  `EVAL` setup.
- **The accessors assert instead of materializing.** In a debug build:
  - `FunctionTable::get(key)` and `contains_key(key)` panic if `key`'s base name has pending
    entries;
  - `iter_all`/`values_all` panic if any entry is pending.

  CI's debug TAP job runs the whole `t/` suite with deferral on, so a read site that skipped
  its choke point fails as a located panic instead of mis-dispatching. This replaces ADR-19845
  §3.1's compile-time claim with a debug-runtime check. Removing the `Deref` still makes every
  read pass through an accessor that carries the assertion.

### 2.2 Which declarations defer (tightens ADR-19845 §3.2)

Everything ADR-19845 §3.2 requires, plus:

- **The routine's resolved package is not `GLOBAL`**, so no key it produces is package-less.
  Every epilogue pass in §1.1 except the key diffs filters on package-less keys or on
  `Pkg::MAIN`. With this rule, those passes provably never match a pending entry. They read
  through a `keys_materialized()` accessor that asserts, in debug, that every pending entry is
  package-qualified.
- **The routine is not named `MAIN`** (`promote_exported_main_to_global`).

### 2.3 The load's own bookkeeping is captured, not recomputed

The `func_keys_before` diffs record "keys this load registered" into
`world.module_registered_functions`. A pending entry records that its load is a module load
(part of the captured context). Materialization then adds the keys it produces to
`module_registered_functions`, as the diff would have. The base-name index eviction needs no
special case: materialization is a registration and evicts its base name like any other.

### 2.4 Import records pending aliases

`import_module`, for an exported family whose source entries are all pending, records a
**pending alias**: an importer-side pending entry, under the importer's base name, that names
the source family and the import's target package and tags. It does not copy definitions.

Materializing that base name first materializes the source family, then runs the same
per-family import step (`rebase_family_entries` / `import_multi_candidate_merged`, or the
ADR-8751 lexical capture) for that one family. The lexical import tables
(`vm_lex_import_call.rs`) consult the pending-alias index on a miss, before falling through to
the registry.

The family-level steps (proto handling, `families_on_registry`, the infix gate) run unchanged
at materialization, one family at a time.

### 2.5 Slice plan (replaces ADR-19845 §4 slices 2-3)

1. **Pending layer and choke points for plain, non-exported, package-qualified `sub`s**, with
   the debug assertions, the `MUTSU_EAGER_REGISTRATION=1` kill switch, and a cold/warm parity
   test in `t/modules/compunit/`.
2. **Multi candidates** (one family materializes together) **and the export registration**
   (`register_exported_sub_inner`'s alias keys become part of the deferred registration).
3. **Pending import aliases** (§2.4), including the lexical-import capture.
4. Measure and close #19845.

## 3. Projected saving

These are projections, not measurements. Each slice measures its own paired A/B under the
`perf-tuning` skill.

| item | today | projected |
| --- | ---: | ---: |
| registration ops (122 pending pushes) | 5.84M | ~0.15-0.25M |
| routines materialized by `use Test; ok 1;` (`plan`/`ok`/`done-testing`-class, ~5 × ~48k) | — | ~0.25M |
| `import_module` (73 pending aliases instead of copies) | 1.10M | ~0.2-0.3M |
| **total** | ~6.9M | **~0.6-0.8M** |

The projection meets #19845's close condition of ≤ 1.5M for registration. A saving of about 6M
would also more than cover the ~2.7M gap to #12026's 20.6M target.

## 4. Alternatives

- **ADR-19845 §3.1 as written.** It materializes everything inside the `use` (§1.1), so the
  saving is roughly zero.
- **Make the epilogue run before the deferral.** Pending entries would be pushed only after
  the epilogue. But the epilogue reads what the mainline registered, so the deferred entries
  would still have to be visible to it. This is §2.2 by another route.
- **Compile-time enforcement of materialization** (a materialized-view token required by
  `get`). It needs `&mut` threaded through ~190 `&self` read sites. The debug assertion gives
  the same located failure for a fraction of the churn.
- **Defer `GLOBAL`-package routines too.** That needs pending-aware versions of the five
  package-less passes, which is real logic duplication. A bare-file module is rare among
  precompiled distributions and can come later if measured.
- **Option A micro-cuts.** They stay independent of this decision and can land meanwhile, but
  they cannot reach the target (ADR-19845 §2).

## 5. Consequences

- A `use` of a large `unit module`/`class` costs O(declarations) pending pushes plus the
  registration of the routines the program uses.
- Correctness rests on the choke points plus the debug assertion. A missed read site is a
  debug panic in CI, never a silent miss in a debug build. In a release build it would be a
  wrong lookup, which is why the kill switch and the verify comparison of ADR-19845 §3.3 stay.
- `GLOBAL`-package and `MAIN` routines keep eager registration.

## 6. Open questions

- Whether `MY::`/`OUR::` enumeration should materialize only the stash's own package rather
  than everything. Starting with everything is always sound.
- Whether a pending alias should also cover a re-export (`use A` inside `B`, re-exported).
  Slice 3 starts by materializing on re-export, which is sound.

## Amendment 2026-12-17: imports inside a module load, `sub`s in a class body, and `is native`

- **Status**: Accepted (2026-12-17, by tokuhirom, as proposed)
- **Carrier issue**: [#18012](https://github.com/tokuhirom/mutsu/issues/18012) (ADR-18012 S2b).
- **Changes**: §2.2 (which declarations defer) and §2.4 (which imports record a pending alias).
  §2.1, §2.3, the kill switch and the debug assertions stay as they are.

### A1. Why

ADR-18012's 2026-12-16 amendments let a warm load skip a declaration's NativeCall `is native`
trait until the declaration is first used. The trait is 72% of `use MagickWand` and about 56%
of the Gnome::Gtk3 test in #18003. The simplest carrier for "run it at first use" is this
ADR's deferred registration: the whole registration, trait included, waits for the first
lookup of the name. A prototype (branch `perf/18012-s2b-defer-native-registration`) does that:

- a listed `is native` declaration (ADR-18012 amendment 2's log entry, keyed by the plan's site)
  passes §2.2 although it has a trait;
- its signature's type aliases (`Pointer`, `N-GObject`: imported type terms) are resolved when
  the op is deferred, in the declaring scope, and carried in the pending entry
  (`ResolvedSignature`). Today a signature that names an alias never defers, because the replay
  has no declaring scope;
- the hoist pass's trait-less copy of the declaration defers with it.

For a program that `use`s such a module directly, this is correct and the trait runs at first
use. It does not help either target, for two reasons this ADR has to address.

1. **MagickWand imports its native modules from another module.** `MagickWand.rakumod` does
   `use MagickWand::NativeCall::Wand` and so on. §2.4 records a pending alias only for a
   program's top-level `use` (`try_defer_import_alias` requires `module_load_stack` to be empty
   or just the module imported). A module's own `use` therefore materializes all 670
   declarations while it imports them. Lifting that one condition in the prototype took the
   warm `use MagickWand` from 1.5 s to 0.095 s (rakudo 2026.11: 0.31 s). But it is not sound
   as it stands: the second call of an imported routine from the importing module's method
   dies with "Unknown function". This happens for a plain trait-less `sub` too.
2. **Gnome::Gtk3 declares its native subs inside `unit class` bodies.** A class body runs as
   its own code object (`run_class_body`), and `try_defer_registration` only defers ops of the
   cache-served mainline itself. So none of Gtk's 941 listed declarations defer.

### A2. Decision

#### A2.1 Imports inside a module load record pending aliases (extends §2.4)

An import that runs inside a module load records a pending alias under the same conditions §2.4
uses for a program's top-level `use`, with one difference. The importing unit is a
cache-served module mainline running under registration deferral, instead of the program.

The failure above comes from bookkeeping, not from the import step. An eager import inside a
module load writes its aliases while that load's import scope is open. The load's epilogue
then records them as the importing module's routines (`module_registered_functions` and the
import scope's own-imports set). That is why a later scope restore, such as the one at the exit
of a method call, puts them back. A pending alias replayed during a method call writes the same
keys, but nothing records them as the importing module's. So the method's scope exit drops
them, and the next lookup finds neither the alias nor a pending entry.

Two rules close that gap:

- The pending alias captures the importing unit and the module whose load ran it, next to the
  package, unit and load stack it already captures (`PendingImportContext`).
- Its replay records the keys it installs as that module's routines, as the load epilogue would
  have (§2.3's rule, applied to aliases). `reinstate_module_functions` then keeps them across
  every later scope restore. `materialized_alias_keys`, today keyed for the program, becomes
  keyed by importing unit.

What still imports eagerly, as today:

- an import into an ADR-8751 lexical import capture (a block-scoped `use`, or a module unit
  whose imports bind lexically);
- a re-export (§6's open question: a module that re-exports what it imported);
- a `sub EXPORT` hook, operators, tokens, protos, and a family with a trait-modified exported
  value (`exported_sub_values`).

#### A2.2 A `sub` in a class body defers (extends §2.2)

A `RegisterSub` op of a class body defers when the class body belongs to the cache-served
mainline being run, and the class is that unit's own top-level class (`unit class`, or a
`class` at the unit's top level). Every other §2.2 condition still applies. "Is this op's code
the mainline" becomes "is this op's code the mainline or one of its top-level class bodies".
The pending entry captures the class body's code object and the package it registered under.
The replay re-enters that package, as it already re-enters the unit's package.

A class body that composes, adds a method or runs a phaser is unaffected: only its plain `sub`
registrations wait. A `my sub` that the class body's own code calls during composition is
looked up by name during composition, so it materializes then, which is the same order as
today.

#### A2.3 `is native` declarations and their resolved signatures (extends §2.2)

As in A1. A declaration whose only user trait is `is native`, listed by ADR-18012's log, defers
when its trait argument only reads a value (a literal or a `&name`). Its alias pass runs when
it is deferred, and the result is carried to the replay. ADR-18012 amendment 2's S2b plan
(a private pending field on `D`, forcing accessors, a ratchet) is replaced by this: the
pending registration is the private field, and §2.1's choke points are the forcing accessors.

### A3. Soundness

#### A3.1 The A1 failure and its fix (A2.1)

The prototype's failure was traced as follows. An eager import that runs inside the load of
module `M` writes its aliases while `M`'s import scope is open. The load epilogue then lists
them in `module_registered_functions`, which `reinstate_module_functions` uses to put them back
after every later scope restore. A pending alias replayed during a call into `M`'s method
writes the same keys, but no one lists them. So the method's scope exit (a function-table
restore) drops the keys. The alias itself was already taken out of the pending index by the
replay, so the next lookup finds neither of them.

The fix is that the replay does the epilogue's part. After it runs the import step, it adds the
keys it installed to `module_registered_functions` (they are `M`'s routines, as with an eager
import) and to `materialized_alias_keys`, keyed by `M`'s unit. Both are written outside any
scope's undo log, as the epilogue's own writes are. Slice 2 ships with these tests, each run
cold, warm and with `MUTSU_EAGER_REGISTRATION=1` against one expected output:

- the A1 reproducer: two calls of an imported routine from `M`'s method, and from two
  different methods;
- a nested chain: the program uses `A`, `A` uses `B`, `B` uses `C`, and `C`'s routine is
  called first from `B`'s method, then from `A`'s;
- same-name collisions:
  - `M` declares its own `sub f` and also imports a different `f` (the redeclaration rule
    must report exactly what the eager path reports);
  - two modules each import a different `f`, and each calls its own;
  - the program declares `f` and uses `M`, which imports `f`;
- a read of the imported name before the first call: `&f`, `&f.name`, `M.can`, `&::("f")`,
  `MY::<&f>` inside `M`, and an `EVAL` inside `M`.

Implementation note (2026-12-17, slice 2). The bookkeeping above was not the cause. The class
body's `use` probe (`registration_class_body_tail.rs`) marks a class as having class-scoped
subs when the `use` added keys under the class's prefix, and it counted only materialized keys.
With the import pending, the class was not marked, so its methods resolved a bare name from
`GLOBAL` and missed the import's `Pkg::name` key. The probe now counts pending alias keys too.
A `Pkg::<&name>` read also materializes the base first. The `module_registered_functions` write
is kept, as the epilogue does it for an eager import. Of the collision cases, "`M` declares
`f` and imports `f`" is a compile-time redeclaration error in rakudo, so it never reaches a
warm load; `M.can` does not list subs. The shipped test covers the rest.

#### A3.2 What a deferred class-body `sub` changes (A2.2)

A deferred `sub` registers when its name is first looked up. These are the declaration-time
effects and where each one ends up:

- **Traits.** A deferred declaration has none, except the pinned `is native`, whose effects
  ADR-18012 amendment 2 proves are confined to the declaration. §2.2's "no custom trait" rule
  stays for everything else.
- **`is export`.** The export metadata (`record_export_metadata`) is written when the op is
  deferred, exactly as for a mainline `sub` today. So `EXPORT::*` and an import see the name,
  and the import records a pending alias or materializes it.
- **Introspection.** `.^methods` and `.^find_method` do not list `sub`s, so they are unchanged.
  `&name`, `M::name`, `::("&name")`, `MY::`/`OUR::` enumeration, `.can`-style name lookups and
  `.WHY` all go through §2.1's choke points, which materialize first.
- **Errors.** The unit was compiled from source with no error on the cold load: a
  cache-served unit has no compile errors to report. A registration-time error (a
  redeclaration) cannot be deferred, because §2.2 refuses a key the table already holds.
  A trait that throws is ADR-18012 amendment 2's case: it raises at the first use.

Rakudo registers a `sub` at compile time and serializes it, so the only differences from rakudo
are timing ones that a program can only see through `--profile`/`--trace` (the registration
shows under the first call). These are the same as for the mainline `sub`s this ADR already
defers.

#### A3.3 How a missed case fails

- **Release.** The registration and the import step are the eager code, run later. So a missed
  choke point or bookkeeping write cannot produce a half-built routine. The lookup either
  materializes and finds the full routine, or finds nothing and raises "Unknown function" /
  `X::Undeclared`. The one silent case would be a lookup that misses the pending entry and
  finds another routine of the same name (an outer `GLOBAL::f`). A3.1's collision tests target
  it, and `MUTSU_EAGER_REGISTRATION=1` turns all of it off.
- **Debug.** §2.1's accessor assertions already panic when a pending key is read without
  materializing. Slice 2 adds a check for the import side. A debug build that resolves a bare
  routine name while a pending alias for that base name is recorded for the running unit
  panics with the name and unit. That makes the "found another routine" case a located CI
  failure instead of a wrong answer. CI already runs t/ under the debug build.

### A4. Gain by part

The parts only pay together. Neither A2.1 nor A2.2 defers a trait without A2.3, and A2.3 alone
helps only a program that `use`s a native-declaring module directly, which neither target does.

| parts | `use MagickWand` (warm, 1.5 s) | Gtk test (warm, 3.5-4.2 s) |
|---|---|---|
| A2.3 alone (measured) | no change | no change |
| A2.1 alone | no change (nothing native is pending) | no change |
| A2.3 + A2.1 (measured, prototype) | about 0.1 s (rakudo 0.31 s) | no change (its subs are in class bodies) |
| A2.3 + A2.2 (projected) | no change | about 1.5-2 s: the trait share (49%) plus the argument (7%) |
| all three | about 0.1 s | about 1.5-2 s |

A2.2 is Gtk's part only. Without it, MagickWand meets #18012's close condition and Gtk stays at
about 5x. A2.2 is the third slice, so it can be dropped after slice 2 if Gtk's measured gain
disappoints. Slice 3's PR measures it before anything else.

### A5. Slices

| slice | content | gate |
|---|---|---|
| 1 | A2.3 (the prototype): `is native` declarations of a mainline defer | parity tests for a program's direct `use`; t/ and roast |
| 2 | A2.1: pending aliases inside a module load, per-unit materialized alias bookkeeping | A3's tests; MagickWand parity and warm timing in the PR |
| 3 | A2.2: plain `sub`s of the mainline's top-level class bodies | Gtk parity and warm timing in the PR |

### A6. Alternatives

| option | verdict |
|---|---|
| ADR-18012's own S2b (a pending trait on `D`, forcing accessors) | rejected: the imported copies of `D` would each need the force, and they are plain values in the importer's tables and env. That is a new forcing path per copy, where this ADR's pending layer already has one choke point per lookup. |
| Stop at ADR-18012 S2a | MagickWand and Gtk stay at 4.7x and 5.1x rakudo |
| Defer only the trait, keep eager registration and eager import | the imported value must already be the decorated routine, so a module's import forces the trait: no gain for MagickWand or Gtk (the prototype without A2.1 shows the same: the import materializes everything) |
