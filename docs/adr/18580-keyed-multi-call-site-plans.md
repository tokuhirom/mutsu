# ADR-18580: Multi sub and operator calls run a keyed call-site plan

- **Status**: Accepted (2026-11-22, by the maintainer); Amendment 1 Proposed (2026-12-22). Conditions: D2 applies only to a winner
  picked by a keyed program, never to a plain call, and its PR carries the `S06-multi` /
  `S12-subset` roast files, `t/routines/dispatch` and an ecosystem parity table.
- **Issue**: [#18580](https://github.com/tokuhirom/mutsu/issues/18580) (`bench-multi-dispatch@section`
  at ~1.75x rakudo; close condition ratio <= 1.00 on that row and its `+jit` row).
- **Builds on**:
  - [#9967](https://github.com/tokuhirom/mutsu/issues/9967) / [#10107](https://github.com/tokuhirom/mutsu/issues/10107):
    the type-keyed `BareMultiPlan` and its `StageProgram` (`src/runtime/multi_dispatch_plan.rs`,
    `src/runtime/multi_dispatch_program.rs`).
  - [ADR-12529](12529-frames-resolve-names-through-the-static-link.md) §2.4: the multi light call
    (`src/vm/vm_multi_plan_light_call.rs`).
  - [ADR-15737](15737-raku-level-call-path-footprint.md) D1: the per-call-site resolved plan.
    D1a (plain method calls) is being built under
    [#18267](https://github.com/tokuhirom/mutsu/issues/18267) (O2 of ADR-18244), and D1b already
    covers multi *methods* and `callsame`/`nextsame` chains. This ADR does not re-decide either.

## 1. Context

`benchmarks/bench-multi-dispatch.raku` has four sections of 30,000 calls each. Local medians of
8 warm runs (release build of main `1d3bd4ae`, 4-core container, raku 2026.11), and callgrind Ir
per iteration with the empty-program baseline (8.4M) removed:

| section | mutsu s | raku s | ratio | Ir / iteration |
|---|---:|---:|---:|---:|
| nominal multi sub (`Int`/`Str`/`Rat`/`Num`) | 0.029 | 0.037 | 0.80 | 10.2k |
| subset / `where` multi sub | 0.082 | 0.053 | 1.54 | 22.8k |
| user `infix:<*>`/`<+>` on `UInt` with `callsame` and `$*modulus` | 0.080 | 0.077 | 1.04 | 23.7k per operator call |
| multi method on a class | 0.093 | 0.054 | 1.73 | 22.7k |

The nominal section already runs on a type-keyed plan and the light call path, and it beats
rakudo. The three losing sections each miss that path for a different reason.

1. **Subset / `where`.** The plan's stage program decides every nominal check once per
   argument-type key (#10107). But a `subset` constraint stays a `ValueCheck::Type { constraint:
   String }`, and every call re-runs `type_matches_value("Small", ..)` by name:
   `resolve_type_in_current_package`, `type_name_binding`, `Symbol::intern`, the base-type check
   and only then the predicate. That is 176M of the section's 685M Ir. Because such a check may run
   arbitrary user code, the program is also not eligible for the multi light call. Each call then
   takes the generic `dispatch_func_call_inner` (505M inclusive), even when the predicate is the
   pure `* < 100` that `SubsetDef::predicate_int_compare` already recognises.
2. **Operator.** A user `multi infix:<*>` is reached through `try_user_infix` →
   `try_user_candidates`. Every call repeats the name-keyed resolution
   (`resolve_function_with_types_keyed`, ~5.0k Ir, of which `run_bare_multi_plan` is 3.7k),
   `core_infix_wins_memoized` (~1.5k) and the proto-body probe (~0.9k). That is about 7.4k of the
   20.7k Ir per operator call, and none of it varies between calls with the same argument types.
   The candidate body (`callsame() mod $*modulus`) is most of the rest.
3. **Multi method.** Multi resolution is ~2.7k Ir per call. The method call frame and bind
   (`call_compiled_method_fast_in_unit`, ~11k Ir for a body of `$n * 2`) is the bulk. That is
   #18267's measured floor (method `$o.m0` 11.2k → ≤3k), not a dispatch cost.

Rakudo's dispatcher specializes a multi call site on the argument types once and keeps only the
value-dependent guards per call. mutsu has the type-keyed half (the plan) but not the site half.
Each call still finds its plan by name, and its value checks are re-resolved by name.

## 2. Decision

### D1. Value checks are resolved when the stage program is built

A stage program is built once per argument-type key. It resolves each value-dependent check to the
cheapest equivalent form then, not per call:

- a `subset` whose predicate is one integer comparison of the value (`predicate_int_compare`), with
  no closure over lexicals and a plain nominal base, becomes `ValueCheck::IntCompare`. Its base type
  is answered by the key, and per call only the comparison runs. `UInt` is the same check
  (`>= 0`). A non-`Int` argument or a user override of the comparison operator falls back to the
  full by-name check, so the verdict is unchanged;
- any other subset keeps `ValueCheck::Type`; a later slice may resolve it to its `Arc<SubsetDef>`
  so the by-name prologue goes, keeping the predicate run as it is.

A check that runs no user code (an inline WhateverCode `where`, an `IntCompare`) is *rerunnable*:
running it twice is unobservable. A program whose checks are all rerunnable is eligible for the
multi light call, as programs with only inline `where`s are today.

### D2. A winner picked by a keyed program binds without re-checking

When the stage program picked the winner, every parameter's nominal type and value constraint has
been verified for these arguments. The light binder then skips those parameters' type checks. It
already skips `where` clauses under the existing `where_verified` flag, and this extends that
flag's meaning from "the `where`s were verified" to "every constraint was verified". This is what
lets a subset-typed parameter use the light bind, which today admits only `FastParamType` names.

This touches the light binder (`src/vm/vm_call_light.rs`, `vm_call_eligibility.rs`), which
#18267 (O2) also changes. Per #18267's split, the D2 change is announced on that issue first, and
whichever PR lands second rebases. It adds a flag, not a new bind path.

### D3. A multi sub or operator call site keeps its resolved plan

The call site of a multi sub or a user operator holds a slot, in the per-interpreter `caches`
subsystem as ADR-15737 D1 requires for thread safety. The slot records the plan it resolved:
`(fn_resolve_gen, family generation, package-search inputs, argument type keys) → Arc<BareMultiPlan>`
and, for an operator, the `core_infix_wins` verdict and the proto-body classification. A call
whose guard matches skips the name lookup, the package search, the plan-key hash and those two
probes. It runs the stage program and calls the winner. A guard miss is the existing path
unchanged (no new slow path: the existing one is the guard-miss tail). The slot shape
(direct-mapped like `call_ic`, or keyed) follows whatever ADR-15737 slice 4 measures and chooses
for D1a, so the two kinds of site slot are one mechanism.

### D4. Multi methods follow ADR-15737 D1b

The multi-method section's remaining cost is the call frame. Its dispatch part becomes D1b of
ADR-15737 once D1a has landed. This ADR adds nothing there beyond D1 and D2, which a multi-method
program also uses.

## 3. Consequences

- Positive: a value-dependent multi with a pure predicate costs about what a nominal one does
  (expected: the subset section from 22.8k toward ~11k Ir per iteration). An operator call drops its
  ~7.4k Ir of per-call resolution. Together with #18267's frame work for the method section, that
  is the margin `@section` needs to reach ratio <= 1.00.
- Positive: no new resolution cache. D1 changes what a program step holds, D3 is a slot pointing
  at the existing plan cache entry, and D2 widens an existing flag.
- Negative: D2 makes the light binder trust the dispatcher. A program that wrongly admits a
  candidate now binds it without the binder's second check, where before the binder would have
  rejected it with a type error. The guard is that D2 applies only to a winner picked by a keyed
  program, never to a plain call. The roast `S06-multi`/`S12-subset` files and `t/routines/dispatch`
  pin it.
- Negative: D3 adds invalidation inputs to a site slot. They are exactly the plan key's own inputs
  plus the generation stamps the plan cache already checks.

## 4. Alternatives considered

- **Cache the winner per (site, value).** Unsound for `where`/subset candidates, and unbounded.
- **Micro-optimize `type_matches_value` by name** (intern once, skip `type_name_binding`). It
  keeps the per-call resolution and the general path, so the subset section stays off the light
  call. The maintainer guidance on #18580 rules out per-op shaving for this row.
- **Fold multi subs into ADR-15737 D1b.** D1b is scoped to method calls and builds on D1a's
  guard. A multi sub or operator has no receiver class to stamp, and its plan already exists
  (#9967), so its site slot is smaller and need not wait for D1a.

## 5. Open questions

- Whether D3's operator slot can also cover `callsame` inside the candidate
  (`dispatch_next_candidate`, ~1.1k Ir): the deferral chain is a property of the plan, so the
  slot could carry it. Decide when D3 is measured.
- The CI runner's ratio (1.75) is higher than this box's whole-benchmark ratio (1.29). Each slice
  quotes the local per-section A/B, and the close condition is read from `bench-history.tsv` only.

## Amendment 1: a chosen multi winner runs on the TRIR tier (#22600)

- **Status**: Proposed (2026-12-22)
- **Issue**: [#22600](https://github.com/tokuhirom/mutsu/issues/22600) (close condition: the
  single-candidate `multi`, `proto`+`multi` (`Int:D`, `UInt:D`) and named-param rows each within
  1.5x of the matching `only` sub row).

### A1.1 Context

Measured on main 9652e22cf1, profiling build, callgrind slope (5k to 15k calls) of
`$acc += f($i, 1.5e0)`, Ir per call:

| declaration | Ir/call | vs `only` |
| --- | ---: | ---: |
| `only sub (Int:D $k, Numeric:D $x)` | 3,898 | 1.00 |
| `multi sub (Int:D $k, Numeric:D $x)`, one candidate | 9,001 | 2.31 |
| `proto (Int:D, Numeric:D) {*}` + one `multi` | 9,273 | 2.38 |
| `proto ($k, $x) {*}` + `multi (UInt:D, Numeric:D)` + `multi (Int:D, ...)` | 11,423 | 2.93 vs `only (UInt:D, ...)` 3,888 |
| `proto`/`multi d($k, $x, :$m = 1)`, no named arg | 11,481 | 1.32 vs `only` 8,693 |
| same, `:m(2)` | 24,307 | 2.89 vs `only` 8,401 |

D3's keyed cache works: the winner is found from the argument type keys (1.1k) without the
ranking. What remains is the tier the winner runs on. An `only` sub with the same body is
TRIR-admitted, and its call runs the TRIR chunk (`try_call_trir`, 3.3k). A multi candidate never
gets a chunk: the TRIR admission in `compile_function_body` rejects every `multi`, because TRIR's
by-name call linkage (`record_trir_routine`, the resolution-cache hit paths that test
`cf.trir.is_some()`) would otherwise call a candidate without its dispatch. So the cached winner
binds through the positional light bind (5.8k), after pushing a multi-dispatch frame (0.6k) and a
samewith context (0.2k).

### A1.2 Decision

**D5. A multi candidate's chunk is kept apart.** The TRIR admission no longer rejects `multi`.
A candidate's chunk goes to a new `CompiledFunction::multi_trir` field, never to `trir`. Every
existing reader of `trir` (the by-name hit paths, `record_trir_routine`'s static `CallTrir`
linkage, frame-lexical calls, zero-parameter calls) is unchanged and still sees `None` for a
multi, so none of them can run a candidate past its dispatch. The field is serialized with the
rest of `CompiledFunction`, and the precompilation cache format version goes up by one.

**D6. Only a winner the dispatch already chose runs it.** `try_multi_light_call`, after it has
taken the winner from the keyed cache or a keyed stage program (D2), runs `multi_trir` when the
winner has one, through the same TRIR entry an `only` sub's call uses (its scope-prototype and
parked-task checks, arity check and parameter binds included). It declines, leaving the stack as
it was, for a junction or Pair argument and a callsite-line marker; the light bind then runs as
today. The admission checks that run before the light bind (the proto guard, the compilation
unit of a registry-resolved body, a test assertion, a wrap) run before this too.

**D7. The dispatch frames are pushed when something can read them.** The multi-dispatch frame
and the samewith context are read only by `callsame`/`nextsame`/`callwith`/`nextwith`/
`nextcallee`/`lastcall` and `samewith`, from the candidate's body or from any routine it calls
(rakudo lets a called sub defer to its caller's dispatcher, and so does mutsu; the test pins it).
So a per-body proof is not enough. They are pushed around the TRIR call exactly as around the
light bind, and skipped only when both hold:

- the process-global dispatcher latch (`samewith_context_possible`) is unset: no compiled code in
  the program has named any of those seven names. The latch is monotonic, so code compiled later
  (an `EVAL`, a `require`) turns the frames back on for every later call;
- the winner's body names no `EVAL`, whose code is compiled while the body runs.

`use Test` names some of them, so test files and most programs that load modules keep the frames.
The skip is what a program that never redispatches saves on top of D6.

**D8. A switch.** `MUTSU_MULTI_TRIR=off` turns D6 off, so a suspected regression can be checked
against the light bind without a rebuild.

### A1.3 Measured (prototype, branch `perf/22600-multi-winner-trir`)

| row | main | D5-D6, frames pushed (`use Test`) | D5-D7, no redispatch name |
| --- | ---: | ---: | ---: |
| `multi (Int:D, Numeric:D)` | 9,001 | 7,371 (1.89x) | 6,453 (1.66x) |
| `proto` + `multi` | 9,273 | 7,639 (1.96x) | 6,745 (1.73x) |
| `UInt:D` proto/multi | 11,423 | 10,238 (2.63x) | 9,282 (2.39x) |
| named `d`, either form | unchanged | | |

This does not meet the close condition by itself. What is left in the `multi (Int:D, ...)` row
over the `only` sub's 3.9k: the type keys (1.1k), the copy of the arguments into a `Vec` and its
drop (~0.4k), and the general `CallFunc` entry that the `only` sub skips through ADR-23021's front
(~1k). The named rows bind through `call_compiled_function_light` or the general binder, which
D6 does not touch (#22600 item 4, shared with #18267).

### A1.4 Consequences

- Positive: a multi call costs what an `only` call costs plus its dispatch, and keeps every
  behaviour the light bind had: the frames when they can be read, the same declines.
- Positive: no reader of `trir` changes, so the static linkage that motivated the `!multi`
  exclusion stays correct by construction.
- Negative: TRIR now compiles every TRIR-admissible multi candidate, which costs compile time for
  candidates that are never called warm. TRIR compiles the same bodies for `only` subs today, so
  the per-routine cost is the known one.
- Negative: D7 relies on the global latch and on the claim that only those seven names read the
  two frames. The redispatch tests in `t/routines/dispatch/multi-winner-trir-tier-redispatch.t`
  (a called routine's `nextsame`, `callsame`, `samewith`, each in a warm loop) and the
  run-time-compiled case in `t/routines/dispatch/multi-winner-trir-tier.t` pin it, as do the
  `S06-multi` roast files.

### A1.5 Alternatives

- **Remove the `!multi` exclusion and set `trir`.** Every by-name path that tests
  `cf.trir.is_some()` would then need its own multi check; one missed path calls a candidate
  without its dispatch. Rejected for D5's separate field.
- **Skip the frames when the winner's own body names no redispatch keyword.** Wrong: a routine
  the body calls can redispatch through them (see D7).
- **A site slot that also holds the winner, so a call skips the type keys and the general
  `CallFunc` entry (ADR-23021's front for multis).** It is the next step for the remaining ~2.5k
  and needs its own guard on the argument kinds. It builds on D6 and is left to a later amendment
  once D5-D7 have landed and the rest is measured.

### A1.6 Found on the way

- #23050: `nextsame` called from a sub that a multi candidate calls makes the multi call return
  the next candidate's value, where rakudo returns from the sub. Present on main with D6 off.
