# ADR-18580: Multi sub and operator calls run a keyed call-site plan

- **Status**: Accepted (2026-11-22, by the maintainer); Amendment 1 Accepted (2026-12-22); Amendment 2 Accepted (tokuhirom, 2026-12-23). Conditions: D2 applies only to a winner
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

- **Status**: Accepted (tokuhirom, 2026-12-22)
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

**D7. The dispatch frames are always pushed.** The multi-dispatch frame and the samewith context
are pushed around the TRIR call exactly as around the light bind. They are read by
`callsame`/`nextsame`/`callwith`/`nextwith`/`nextcallee`/`lastcall` and `samewith`, from the
candidate's body or from any routine it calls (rakudo lets a called sub defer to its caller's
dispatcher, and so does mutsu; the test pins it). Code that names one of those can also arrive
while the body runs, from anywhere the body reaches: an `EVAL` or `EVALFILE` in a callee, a
`require`, `&EVAL` passed as a value, `&::('nextsame')`, another thread. No static or latch-based
proof covers all of these, so the frames are never skipped. Skipping them was measured at
~0.8k Ir per call (A1.3) and is left out of this amendment.

**D8. A switch.** `MUTSU_MULTI_TRIR=off` turns D6 off, so a suspected regression can be checked
against the light bind without a rebuild.

### A1.3 Measured (prototype, branch `perf/22600-multi-winner-trir`)

Ir per call; the `only` rows are 3,898 (`Int:D`) and 3,888 (`UInt:D`).

| row | main | D5-D8 | ratio to `only` |
| --- | ---: | ---: | ---: |
| `multi (Int:D, Numeric:D)` | 9,001 | 7,224 | 1.85 |
| `proto` + `multi` | 9,273 | 7,521 | 1.93 |
| `UInt:D` proto/multi | 11,423 | 10,085 | 2.59 |
| named `d`, either form | unchanged | unchanged | |

(A version that skipped the frames when no code named a redispatch keyword measured 6,453 /
6,745 / 9,282; dropped per D7.)

This does not meet the close condition by itself. What is left in the `multi (Int:D, ...)` row
over the `only` sub's 3.9k: the two frames (0.8k), the type keys (1.1k), the copy of the
arguments into a `Vec` and its drop (~0.4k), and the general `CallFunc` entry that the `only` sub
skips through ADR-23021's front (~1k). The named rows bind through `call_compiled_function_light`
or the general binder, which D6 does not touch (#22600 item 4, shared with #18267).

A multi imported from a module is not reached at all: `use`d `multi sub m3(Int:D, Int:D)` costs
26.2k Ir per call, the same before and after, because the light cache serves a registry-resolved
body only inside the caller's own compilation unit (`try_multi_light_call`). Quantile's Chebyshev
chain is that shape, so this amendment does not move Quantile; the imported case is the next
step (#22600 item 1, the call-site slot).

**Compile cost.** A generated module of 450 multi candidates that all get a chunk (150 names x 3
signatures, one-expression bodies), callgrind, whole run. The baseline is a build of `main` from
earlier the same day, so a few unrelated commits are in the difference:

| | before | D5-D8 | change |
| --- | ---: | ---: | ---: |
| `use` with no precomp (compile + store) | 364.3M | 374.9M | +2.9% (~24k Ir per candidate) |
| `use` from precomp | 47.4M | 47.5M | +0.3% |
| the same declarations inline in the script | 247.9M | 254.3M | +2.6% (~14k Ir per candidate) |
| precomp `.code` file | 724,169 B | 749,637 B | +3.5% (~57 B per candidate) |

The cost is paid once per candidate at compile time, so the chunk is built eagerly, as an `only`
sub's is; building it after a few calls would add a per-call counter to every multi call and keep
the chunk out of the precomp file.

**The chunk survives precompilation.** A multi called inside its own module, loaded from precomp,
runs its chunk (checked by the call counts of `run_trir_routine`): 9,597 -> 7,705 Ir per call.

**Which candidates get one.** The admission is exactly the `only` sub's, limits included:

- a body TRIR cannot type gets no chunk. `Int:D`/`Num:D` arithmetic such as `$a + $b * 3` is one
  (9.4k as a `multi`, 6.6k as an `only` sub, both on the light bind);
- a routine declared `is export`, or declared inside a `module Q { ... }` block, was observed to
  run no chunk, as `only` and as `multi` alike. The cause is not established here. It matters for
  the imported-multi step, which starts by finding it.

### A1.4 Consequences

- Positive: a multi call costs what an `only` call costs plus its dispatch, and keeps every
  behaviour the light bind had: the frames when they can be read, the same declines.
- Positive: no reader of `trir` changes, so the static linkage that motivated the `!multi`
  exclusion stays correct by construction.
- Negative: TRIR now compiles every TRIR-admissible multi candidate, which costs compile time for
  candidates that are never called warm. TRIR compiles the same bodies for `only` subs today, so
  the per-routine cost is the known one.
- Neutral: what a candidate's body observes is what an `only` sub's TRIR body observes, inside the
  same dispatch frames the light bind gave it. `t/routines/dispatch/multi-winner-trir-tier.t`
  pins, each in a warm loop and against rakudo: the `--> Int` return check
  (`X::TypeCheck::Return`), `return`, `&?ROUTINE` (name and signature), `callframe(0)` and
  `callframe(1)`, the backtrace naming the candidate, a call through `&name` as a value, an
  inner-scope multi shadowing a warm one, a `.wrap` after warming, and the winner going on after a
  callee `EVAL`s a redispatch mid-run. `t/routines/dispatch/multi-winner-trir-tier-redispatch.t` pins a called
  routine's `nextsame`, `callsame` and `samewith`. The `S06-multi` and `S06-advanced` roast files
  cover the rest.

### A1.5 Alternatives

- **Remove the `!multi` exclusion and set `trir`.** Every by-name path that tests
  `cf.trir.is_some()` would then need its own multi check; one missed path calls a candidate
  without its dispatch. Rejected for D5's separate field.
- **Skip the frames when the winner's own body names no redispatch keyword.** Wrong: a routine
  the body calls can redispatch through them (see D7).
- **Skip the frames under a process-wide latch** ("no code names a redispatch keyword", plus a
  second latch for anything that brings in code at run time). Saves ~0.8k Ir per call, but `use
  Test` and most modules set the first latch, and the second would have to cover every way code
  arrives mid-call (`EVAL` in a callee, `require`, indirect `&::(...)`, another thread). Left out;
  if the frames matter later, making their push cheaper (no `String` name, no argument `Vec`)
  helps every multi call without a proof.
- **A site slot that also holds the winner, so a call skips the type keys and the general
  `CallFunc` entry (ADR-23021's front for multis).** It is the next step for the remaining ~2.5k
  and needs its own guard on the argument kinds. It builds on D6 and is left to a later amendment
  once D5-D7 have landed and the rest is measured.

### A1.6 Found on the way

- #23054: a redispatch keyword inside an `EVAL` finds the enclosing multi's dispatcher on mutsu,
  where rakudo dies with "not in the dynamic scope of a dispatcher". Same with D6 off; D7 keeps
  today's behaviour, so the fix is independent of this amendment.
- #23050: `nextsame` called from a sub that a multi candidate calls makes the multi call return
  the next candidate's value, where rakudo returns from the sub. Present on main with D6 off.

## Amendment 2: a call of an imported multi family skips the dispatcher funnel (#22600)

- **Status**: Accepted (tokuhirom, 2026-12-23)
- **Issue**: [#22600](https://github.com/tokuhirom/mutsu/issues/22600)

### A2.1 Context

`use M;` binds a multi family `M` exports to a *dispatcher value*: a code object that captured the
family's candidates. A call of it does not reach the call-site caches of D3 and Amendment 1. It runs
`exec_lex_import_call_site` -> `exec_call_on_code_var_op` -> `vm_call_on_value_at` ->
`call_sub_value_container` -> `call_captured_candidates` -> `call_captured_multi_winner`, the path a
code object of unknown shape takes.

Measured on `perf/trir-admits-traited-routines` (main of 2026-12-22 plus the exported-sub fix),
profiling build, callgrind slope over 2,000 calls of `$r = f($i, 1)`, loop included:

| the imported routine | Ir per call |
| --- | ---: |
| `only sub onl(Int:D $a, Int:D $b) is export { $a }` | 4,272 |
| `multi sub mul(Int:D, Int:D) is export` + `multi sub mul(Str:D, Int:D)` | 22,715 |
| `multi sub mwh(Int:D $a where * >= 0, Int:D)` + `multi sub mwh(Int:D, Int:D)` | 24,102 |

Where the 22.7k goes (inclusive, per call, `mul`):

| part | Ir |
| --- | ---: |
| finding the import binding, and asking whether the plain by-name call would do | ~2,900 |
| `exec_call_on_code_var_op` and `vm_call_on_value_at` around the call (argument vector, sources) | ~1,400 |
| `call_sub_value_container`: what kind of code object is this, is its family live by name | ~5,000 |
| `call_captured_candidates`: candidate vector, plan key, program | ~4,000 |
| `call_captured_multi_winner`: frames, winner admission | ~2,000 |
| the winner on the light bind | ~4,800 |

All but the last two answer questions whose answers do not change between two calls with the same
argument types: the binding, the dispatcher's kind, by-name liveness, and the winner.

**What it is worth.** Any program that calls an exported multi in a loop pays it. In Anton's
Quantile-regression, `chebyshev-t($k, $x, :method)` costs 171.7k Ir per call, of which the funnel is
~20k; `b-spline-basis` costs several hundred thousand with the same ~20k. So the gain there is a
single-digit percentage of a call and less of the program; the micro rows roughly halve (A2.3 has
the prototype's measurements).

### A2.2 Decision

**D9. A table of settled imported calls, which owns nothing.** `imported_multi_cache` maps

- the dispatcher, by the identity of its `SubData`,
- the running package, the innermost routine's lexical package and the running compilation unit,
- the argument type keys, named arguments included (`multi_arg_type_keys_with_named`),

to the captured plan the funnel reached (`BareMultiPlan`: the stage program and the deferral chain).
It is probed in `exec_lex_import_call_site`, as soon as the site's binding is known to be a
dispatcher value, and not for a call with a `|` argument or in lvalue context.

*Lifetime.* Both the dispatcher and the plan are held **weakly**. An entry therefore never keeps a
captured environment, or an object with a `DESTROY` in one, alive, and adds no edge for the cycle
collector to look at: the plan stays owned by `bare_multi_plan_cache` and the dispatcher by the import
set, as today. An address cannot be reused while a weak handle names it, so comparing it is safe; a
dead plan answers "miss".

*Size.* The table is a fixed array of 64 entries, indexed by a hash of the dispatcher and the
argument keys; a new entry replaces what its slot held. Nothing has to be swept: an entry of a dead
dispatcher or of an earlier generation costs its slot until something else takes it, and at worst 64
emptied `SubData` allocations wait for that. A `use` inside a routine, a block or an `EVAL`, which can
make a new dispatcher each time it runs, replaces entries and cannot add to them.

**D10. Only what the funnel settled is recorded.** The funnel records an entry when, and only when,
it took the captured-candidate walk through a keyed plan and none of its other exits: no by-name
call, no `proto` with a body, no `.assuming` primer, no core routine, no wrapper, no autothreading,
no `is rw` candidate, no `add_dispatchee`d candidate. The table has no classification of its own
that could disagree with the funnel's.

A dispatcher whose keyed call came back unrecorded is noted in a second fixed array of 64 (a weak
handle and the generations of D11), and its calls skip the argument keys until a generation moves.

**D11. When an entry stands.** It carries the registry generation, the `proto` generation, the subset
count and the operator-import generation, compared exactly, which cover a new candidate, a `proto`,
a block's registrations coming and going, and an `EVAL` that declares. The import itself needs no
tag: the site still looks its binding up, so another import gives another dispatcher. What lives on
the routine rather than in the registry is asked per call: once anything in the process has been
wrapped, or had a role composed into a routine, the table is not used at all, and a dispatcher with
an added dispatchee never is. A `Proxy`, a Junction or a callsite-line marker among the arguments
declines before the key is looked up, and the funnel runs as today.

**D12. A hit does what `call_captured_multi_winner` does.** Value checks (`where`, subset) run
through the stage program on every call, once. The deferral frame and the samewith context (over
the dispatcher value) are always pushed, for D7's reasons, and the declaring package's statics are
injected as today. The winner runs, in this order, on `multi_trir` (D6, through the entry that
enters the callee's compilation unit), on the verified positional light bind where
`call_captured_winner_light` admits it, and otherwise on the general closure call. So a winner with
named parameters saves the funnel but keeps its present binder: binding it on the named light path
was measured at -1.2% of a `b-spline-basis` call and dropped, because the body could then read its
caller's environment by name. A call no candidate accepts goes on to the funnel's own tail (the
slurpy catch-all, the built-in operator, `X::Multi::NoMatch`) with the verdict in hand, so a `where`
that said no is not run again.

**D13. Checks.** `MUTSU_IMPORTED_MULTI_CACHE=off` turns the probe off. In a debug build a hit whose
family reads no value repeats the funnel's decisions (kind, liveness, pick) and asserts the same
winner and chain; a value-reading family is left out of the assertion because repeating it would run
user code twice.

### A2.3 Measured on a prototype

Branch `perf/22600-imported-multi-cache`, profiling build, callgrind slope (2,000 -> 6,000 calls; 100 ->
400 and 50 -> 200 for the last two), loop included, the same binary with
`MUTSU_IMPORTED_MULTI_CACHE=off` and on:

| | off | on | |
| --- | ---: | ---: | ---: |
| `mul($i, 1)`, two positional candidates | 21,831 | 9,862 | -55% |
| `mwh($i, 1)`, one candidate with a `where` | 24,552 | 12,497 | -49% |
| `nmd($i, k => 1)`, a required named argument | 47,342 | 34,822 | -26% |
| `chebyshev-t` (named argument, Quantile) | 173,565 | 159,200 | -8.3% |
| `b-spline-basis` (named argument, Quantile) | 527,426 | 511,491 | -3.0% |

An earlier draft estimated 6-8k for the first row, 8-10k for the second and -11% for `chebyshev-t`.
The prototype falls short of all three: the winner's own call (argument copies, frames, statics)
costs more than was assumed. The `chebyshev-t` wall time (five alternating runs of 20,000 calls) is
inside the noise of the machine, so no wall-time gain is claimed for Quantile.

What the table costs a call it does not help:

| | off | on | |
| --- | ---: | ---: | ---: |
| always a miss: 200 argument classes in rotation, each new to its slot | 27,226 | 28,428 | +1,202 (+4.4%) |
| never recorded: a family with an `is rw` candidate | 120,183 | 120,352 | +169 (+0.1%) |

The first is the argument keys, computed once by the probe and once more by the funnel, plus the
recording. It takes more live argument-type tuples than the table has slots. A call site that
alternates a few types hits.

### A2.4 Consequences and risk

- The risk is a stale entry: calling a candidate the funnel would no longer pick. D10 keeps the
  recording side honest, D11 names what can change, and D13's assertion runs over the whole `t/` and
  roast in the debug build. A hole shows as an assertion there, or as a wrong candidate in release
  for an event no test covers.
- Tests, each compared with rakudo: an import in a block and the same name outside it; two modules
  exporting the same family name to two units; a candidate added by `EVAL` between two calls of one
  site; `.wrap` and `.unwrap` of the import and of one candidate; `callsame`, `nextsame`, `samewith`
  and `callwith` from the winner; a `where` that counts its runs, matching and not; a Junction and a
  `Proxy` argument; a module-private helper and operator of the same name as the program's
  (`t/modules/import-export/imported-routine-typed-tier.t` has the last two families already).
- On a repeated call, that is on a hit: `callframe`, a dynamic variable through `CALLERS::`, the
  winner's name in a backtrace, `return`, the `--> Type` check, `X::Multi::NoMatch`. The prototype
  passes these and rakudo agrees (19 tests).
- Threads: four threads calling one import while a fifth wraps and unwraps it. The table belongs to
  one interpreter, so threads do not share it. The prototype ran this 8 times with the right sums and
  no crash.
- Lifetime: a unit test that drops a dispatcher with a live entry and finds its environment released,
  and one that records more dispatchers than there are slots and finds the table no longer. In the
  prototype, 1,000 `EVAL`s that each `use` the module and call the import twice take the same resident
  memory with the table on and off (60 -> 65 MB, flat from the 400th on).
- The existing suites `t/modules/import-export` and `t/routines/dispatch` (937 files) pass on the
  prototype with the table on and off. A debug build with D13's assertion ran all of `t/` without a mismatch.

### A2.5 Alternatives

- **Bind an imported family by name in the importer.** The call would take D3's path as it is. But
  two units import different families under one name, which is why ADR-8751 moved imports out of the
  registry; by-name visibility rules would come back.
- **Only trim the funnel.** Its steps are 0.3-1k each and none dominates; the last slices of this kind
  gave 1-3% each.
- **Hold the dispatcher strongly.** Saves two weak upgrades per hit, but then a dead import's captured
  environment lives until its slot is reused, and `DESTROY` with it.
- **Cache per call site instead of per interpreter.** Saves the hash probe (~0.3k) but needs a
  mutable slot per site shared between threads. It can be added over the same entry later.
