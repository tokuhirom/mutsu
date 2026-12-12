# ADR-19845: A precompiled unit's routines are registered on first lookup, by the same registration code

- **Status**: Accepted (2026-12-12, option C; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21114#issuecomment-7644523531); §3.1, §3.2 and §4 amended by [ADR-21203](21203-deferred-registrations-visible-to-load-epilogue-and-import.md)
- **Date**: 2026-12-12
- **Carrier issue**: [#19845](https://github.com/tokuhirom/mutsu/issues/19845) (sub-issue of
  #19821, `use Test` load cost)
- **Amends**: [ADR-12026](12026-precomp-hit-loads-from-facts-and-decodes-lazily.md) §2.3
  ("registration stays executed code, and becomes cheap"), if Option C is accepted. Option B
  would supersede that section instead.
- **Related**: [ADR-19206](19206-lazy-builtin-class-catalogue.md) (built-in classes
  materialized on first lookup — the same shape, applied to the class registry),
  [ADR-18012](18012-precompiled-modules-replay-recorded-begin-time-state.md) (BEGIN-time
  replay), ADR-11756 (compiled-bytecode precompilation)

## 1. Context

On a warm precompilation cache, `mutsu -e 'use Test'` still runs one `RegisterSub` op per
`sub` declaration of `Test.rakumod`. There are 122 of them, plus 73 export registrations
into the importer. The figures below were recorded on the issue (callgrind, non-incremental
release build, warm cache):

| item | Ir |
| --- | ---: |
| `exec_register_sub_op_in_registry` (before #20355) | 7.23M |
| after #20355 (hoist/source-order multi reuse) | 6.57M |
| of which `register_sub_decl_with_metadata` (122 calls, before #20355) | 4.50M |
| of which `register_exported_sub_inner` (73 calls) | ~1.5M |
| close condition | ≤ 1.5M |

That is ~50k Ir per routine. The cost is spread thinly over `format!`, `Symbol::intern`,
`qualified`, `FunctionDef`/`ParamDef` handling, multi-family refreshes and export aliasing,
with no hot spot.

ADR-12026 §2.3 chose to keep registration as executed code and make each write cheap. Its
§6 records that the cheap-write route has run out of large items:

- shared parameter data: −3.0% of the load;
- a native decl-plan codec trial: −0.34%, not merged;
- an O(1) hoisted re-registration trial: +0.02%, not merged;
- `CowTable` for the large registry tables: −1.2M;
- memoized base names.

The #19845 work found the same thing. A prototype that inserts recorded registry entries
directly, bypassing the per-declaration path (branch
`perf/19845-registration-effects-prototype`, no PR), saved only another 0.53M, and it did
not have complete effect coverage.

The structural fact behind all of these results: **a typical importer uses a handful of the
routines a module registers.** ADR-12026 §6 counted that a `use Test; ok 1;` run decodes 2
of Test's 62 routine *bodies*, because bodies are already lazy (§2.2). Registration is the
remaining eager per-routine work, and it is paid for all 122.

## 2. Options

### Option A: keep executing every registration, keep cutting per-write cost (status quo)

Continue ADR-12026 §2.3: remove the `format!`s, the `Debug`-string `same_signature`
comparison, repeated interning and the like, one PR at a time.

- **Pro:** no new mechanism; every registration path stays the one that is tested.
- **Con:** the measured items are 0.2–0.5M each, and the last three trials were under the
  ~2% noise floor. Reaching 1.5M from 6.57M means removing ~80% of a cost that has no hot
  spot. Nothing in the profile suggests that is reachable.

### Option B: record the registry delta at precompilation and replay it (supersedes ADR-12026 §2.3)

The issue's original outline. At first compile, record what the declaration ops wrote:

- function-table entries with their keys and multi families;
- export tables;
- callable ids;
- multi-overload rows;
- proto visibility.

A warm load then applies the delta in one pass, behind guards that fall back to execution
whenever the delta depends on importer state: same-name user subs, user
`trait_mod:<is>` handlers, `EVAL` shadowing, the importer's package.

- **Pro:** removes the work entirely, not only for unused routines.
- **Con:** this is exactly the alternative ADR-12026 rejected: a second, parallel
  implementation of registration whose validation surface is every input
  `register_sub_decl_with_metadata` reads, and it drifts with every change to that function.
- **Con:** the one prototype saved 0.53M, because building the recorded entries' values and
  re-keying them per importer is still per-routine work.
- **Con:** a missed guard is a wrong dispatch, not a slowdown.

### Option C: defer each routine's registration until its name is first looked up (recommended)

A precompiled unit's `RegisterSub`/export ops still run in order. When the unit is served
from the cache and the declaration is *deferrable* (§3.2), an op does not build the
`FunctionDef`. It records a **pending registration**, `(name key(s), plan index, unit
handle, captured registration context)`, in a per-table pending layer.

The pending registration is **materialized by running the very same
`register_sub_decl_with_metadata` / `register_exported_sub_inner` code**, with the context it
captured. That happens the first time anything:

- looks up one of its keys;
- writes a key it shares (a redeclaration, a multi candidate of the same name, an import
  of the same name);
- enumerates the table.

This is ADR-19206's pattern ("materialized on first lookup") applied to the routine table,
and ADR-12026 §2.2's lazy bodies taken one step further.

- **Pro:** one implementation of registration; it simply runs later. No delta format, no
  re-keying, no parallel validation surface. ADR-12026's reason for rejecting B does not
  apply.
- **Pro:** the per-load cost becomes O(pending entries) pushes, plus full registration only
  for the routines the program touches. With bodies already lazy, the routines a test file
  never calls cost nearly nothing.
- **Pro:** a fall-back is trivial and always sound: register eagerly, as today.
- **Con:** registration has order-dependent effects (redeclaration errors, multi-family
  merges, proto visibility, callable-id order). Correctness rests on the invariant that
  *every* read or write of the routine table goes through an API that materializes the
  affected pending keys first. There are ~25 whole-table enumeration sites in `src/runtime`
  today (`git grep -nE 'functions(\(\))?\.(iter|keys|values)\('`), and all must go through it.
- **Con:** an error raised by registration (for example `X::Redeclaration` between two
  imported modules) would surface at first use instead of at `use`. §3.2 keeps every
  declaration that can raise one eager.

### Option D: a compile-time registration image (variant of B)

Serialize the fully built `FunctionDef`s and keys at precompilation, and insert the
ready-made `Arc`s on load, keeping guards as in B.

- **Pro:** less work at load than B, because the values are not rebuilt.
- **Con:** the same dual-mechanism and guard problem as B. `FunctionDef` holds
  load-time-resolved state (type aliases, class-relative constraints, the source-file
  stamp), which ADR-12026 §2.3 already found cannot be frozen in general.

## 3. Recommendation: Option C

### 3.1 The pending layer

- `FunctionTable` (`src/runtime/function_table.rs`) gains a `pending` map: key →
  `PendingRegistration`. The same goes for the export/alias tables that
  `register_exported_sub_inner` writes.
- The existing `Deref<Target = FunctionMap>` is replaced by explicit accessors:
  - `get(key)` materializes `key`'s pending entries, then reads;
  - `iter_all()` materializes everything, then iterates;
  - `map_mut()` materializes the keys being written.

  Removing `Deref` makes the compiler find every raw access. That is the enforcement of the
  §2 invariant, not a convention.
- The version stamp is renewed when a pending entry materializes, as for any write. Memos
  keyed on the version stay sound because materialization *is* a write.
- `FunctionTableTransitions` already memoizes "this content plus this write gives this
  content". Materialization goes through the same `install`, so it inherits that memo.

### 3.2 Which declarations defer

A declaration defers only when all of these hold. Anything else registers eagerly, exactly
as today:

- the unit was served from the precompilation cache, and ADR-12026's load facts are
  present;
- the declaration has no `custom_traits` (no user `trait_mod:<is>` at registration);
- it is not `supersede`, not `is export` into a package that already has the key, and not
  in a scope the importer can see as already defined. Decide this from the facts' recorded
  key set against the live table at the moment of the op. One hash lookup per key is the
  per-load cost that remains;
- it is not a `proto` or an `only` that a later declaration of the same unit could
  conflict with. Those stay eager so that the unit's own redeclaration errors keep their
  position.

The captured context is whatever the op reads from the interpreter beyond its plan: the
current package, the unit handle, the scope and the hoisting pass. Slice 1 enumerates it
from `exec_register_sub_op_in_registry`'s reads, and a debug assertion re-derives it at
materialization and compares.

### 3.3 Verification

- `MUTSU_EAGER_REGISTRATION=1` forces today's behaviour. CI runs the `t/` precomp subset and
  the ADR-18393 parity set under both settings, in the shape of `MUTSU_PRECOMP_VERIFY`.
- Verify mode: at process exit, materialize everything and compare the resulting table
  (keys, families, export rows, callable ids, modulo order-only renumbering) with an eager
  registration of the same program.

## 4. Implementation plan (if C is accepted)

1. **Accessor migration, no behaviour change.** Replace `FunctionTable`'s `Deref` with
   `get`/`iter_all`/`map_mut`, and convert the ~25 enumeration sites and all key reads. This
   is a mechanical, large and reviewable PR, and it settles the invariant before anything is
   deferred.
2. **Pending layer plus deferral for plain `sub` declarations** of a cache-served unit (no
   traits, no multi, no export), with the kill switch and the verify comparison. Tests: a
   cold/warm parity script in `t/modules/compunit/` that calls, introspects (`&foo.signature`,
   `MY::.keys`-style enumeration), redeclares and wraps deferred routines.
3. **Multi candidates and export registrations**, the 73 `register_exported_sub_inner`
   calls and the multi-family refresh. Pending entries of one family materialize together.
4. **Measure and close.** The close condition is the issue's: ≤ 1.5M for registration under
   `mutsu -e 'use Test'`, warm, non-incremental release build, with the roast whitelist and
   the ADR-18393 parity set unchanged. Quote the paired A/B per the `perf-tuning` skill.

Each slice runs `scripts/dev gate --focus t/modules roast/S10-packages roast/S11-modules`.

## 5. Consequences

- `use` of a large module costs roughly O(declarations) small pushes, plus full
  registration of what the program uses.
- An error that only registration can raise, between two *deferred* declarations, can move
  to first use. §3.2 keeps every declaration that can raise one eager, and a test pins that
  `X::Redeclaration` between two imports is still raised at `use`.
- ADR-12026 §2.3's "registration stays executed code" holds. It runs later.

## 6. Open questions

- Whether the `MY::`/`OUR::` pseudo-stash enumerations should materialize everything or only
  the stash's own package. Slice 1 starts with "everything", which is always sound.
- Whether module-level `our sub`s (package stash entries) defer in slice 2 or stay eager
  until slice 3.
