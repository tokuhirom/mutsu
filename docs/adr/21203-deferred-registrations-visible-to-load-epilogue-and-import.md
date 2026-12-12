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
