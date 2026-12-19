# ADR-22757: Cheaper rx rule calls first, then native code for straight-line rx regions

- **Status**: Accepted (tokuhirom, 2026-12-19); R1 landed (-10.9% with the early proto
  fail, see §6); R2 not started: its upper bound is below its stop rule (§6.2)
- Date: 2026-12-19
- Issue: [#22757](https://github.com/tokuhirom/mutsu/issues/22757), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's Armenian benchmark)
- Answers: [ADR-0135](0135-regex-compiles-to-a-backtracking-program.md) D8 ("JIT is later, and
  separate": a lowering of rx programs through Cranelift needs its own ADR).
- Related: [ADR-22739](22739-method-level-specializing-tier.md) (type-specialized routine
  bodies, being implemented), [ADR-0004](0004-jit-strategy.md) (Cranelift),
  [ADR-0127](0127-every-ltm-measurement-runs-the-nfa.md) (LTM NFA),
  [ADR-0009](0009-regex-code-assertion-execution-model.md) (code in regexes),
  [ADR-10488](10488-capture-levels-are-written-in-place.md) (capture levels and trails).

## Decision question

After the mixin and LTM work of 12-19 (PRs 22744, 22751, 22756), what is left of Anton's
Armenian benchmark is mostly the rx engine running grammar rules. Should mutsu lower rx programs
to native code, as ADR-0135 D8 anticipated, and how does that relate to ADR-22739, the
method-level tier now being built?

## 1. Context

### 1.1 Where the time goes

Fixed-order Armenian proxy (`from-numeric-word-form` over a fixed list of languages, the same
work as the benchmark without its hash-ordered language tries), callgrind, profiling build,
warm, after PR 22756: **2.809G Ir**.

| block | Ir | share |
|---|---:|---:|
| `Grammar.parse` (all of it) | 2,146M | 76% |
| - rx op loop and the inlined rule-call protocol (`rx_run_in` self) | ~540M | 19% |
| - rule-call helpers: call-target cache 72M, `rx_call_rule_frame` 53M, parameter / qq / dynvar installs 61M | ~186M | 7% |
| - capture levels (`Levels::open/rewind/close/edit` self and copies) | ~90M | 3% |
| - grammar actions (method calls made while filing subrule matches) | 454M | 16% |
| - LTM proto ranking (`ltm_rank_proto`, NFA runs included) | 347M | 12% |
| module mainline (grammar and role composition of 18 language mixins) | ~370M | 13% |
| the rest (startup, script, output) | ~290M | 10% |

The parse makes 783,869 rule calls. The rx loop and the call protocol together cost about
**930 Ir per rule call**, before any action or LTM work.

Wall time: mutsu 0.61 s, rakudo 1.3 s, rakupp 0.34 s.

### 1.2 What ADR-0135 D8 asked for

D8 reserved native code for "a measured case where the `RxVm` dispatch loop itself is the
majority cost". It is not the majority here: the loop and the protocol are about 26-29% of the
run. They are the largest block left in the parse, and no other single change removes more.

### 1.3 Why the loop costs what it costs

A grammar rule in this benchmark is short: a literal or a class, a few alternatives, a call to
another rule. Per rule call the engine:

- looks up the call target in a thread-local map and clones its `Arc`s;
- asks four "does this rule need X" questions (parameters, qq thunks, token captures, dynvar
  declarations), each a lookup, each answering "no" for almost every call;
- pushes a frame and a capture level, runs a handful of ops through the `RxOp` match, and pops
  them, journaling each edit for backtracking.

Most of that is per-call bookkeeping whose answer is a property of the callee, fixed when the
callee's program is resolved. The rest is op dispatch over sequences that cannot backtrack
inside themselves (a literal, a class run, an anchor).

## 2. Decision

Three stages, each landed only when it meets its exit target. The first is interpreter work;
native code comes second, and only for regions that need no backtracking machinery.

### D1. Stage R1: a resolved callee carries its call plan

When `rx_call_target` resolves a callee, it also computes, once per (callee, generation):

- whether the callee takes parameters, has qq thunks, token captures or dynvar declarations;
- whether it needs a capture level of its own or can file into a span (a rule whose match is
  only its span and its subrule captures);
- the callee's first-character set (the LTM gate it already has), so a call that cannot match
  at `pos` fails before any frame is pushed.

The call op reads these flags instead of asking per call. The cache moves from a thread-local
map to a per-call-site slot in the program (the program is shared and immutable, so the slot
is a small lock-free cell keyed by (package, generation), falling back to the map on a miss).

**Invalidation.** A plan is valid for one (call site, dispatch package) under the epochs it was
computed with, and is recomputed when any of them moved:

- `TOKEN_DEFS_GEN`, which every write to the token tables already bumps: a rule redefined, a
  mixin or role composition that registers rules (its resolution may now land elsewhere), an
  `augment`, an `EVAL` or module load that declares rules. The call-target cache uses this key
  today; the plan adds nothing new for these cases.
- The qq-thunk and token-capture tables. They are written outside the token-definition path,
  so each gets an epoch of its own, bumped on every write. A plan records both.
- The dynvar declarations are a property of the parse (the grammar whose `.parse` is running
  installs its table, `establish_grammar_dynamic_vars`), not of the callee alone. Installing a
  table bumps a dynvar epoch, and a plan computed under another table is stale. A nested
  `.parse` of another grammar therefore recomputes plans, and restoring the outer table bumps
  the epoch again.
- Parameters: whether the callee declares any is a property of its definition (covered by
  `TOKEN_DEFS_GEN`). Whether a call passes arguments is a property of the call op, fixed in the
  program. A call whose arguments are not the plan's shape (count, named) takes today's path.

A plan never caches a value read at run time (an argument, a dynamic variable's value, a
lexical regex): `<&r>` and other lexical calls stay uncached, as today.

**Switch and cross-check.** `MUTSU_RX_CALL_PLAN=off` makes every call take today's path (the
map lookup and the four questions). In debug builds every plan hit also computes the answers
the current way and `debug_assert`s that they agree, in the shape of ADR-22704 D4; CI's debug
`t/regex`, `t/grammar` and `roast/S05-*` runs exercise it.

Exit target: rule-call helpers and the call path in `rx_run_in` at most half of today's per
call (~930 Ir → ≤ 500 Ir); Armenian proxy -10% or better.

**Stop rule.** If R1 measures less than -5% on the Armenian proxy, or above 650 Ir per rule
call, R1 lands what it has as its own PR, R2 does not start, and the ADR is amended with the
numbers before anything else is built.

### D2. Stage R2: straight-line regions compile to native matcher stubs

A *straight-line region* is a run of rx ops with no choice point inside it: atoms, atom runs
that are possessive (ratchet) or bounded-and-anchored, anchors, `Ws` in a rule, literal
strings, character classes. The rx compiler marks the maximal such regions in a program.

A hot region (entered more than a threshold number of times) is lowered through Cranelift to a
function `fn(subject: &[char], pos: usize) -> isize`: the end position, or -1 for failure. The
rx loop calls it in place of the region's ops. Atom tests call the same Rust primitives the
interpreter calls (ADR-0135 D4: one definition of what an atom matches); the native code only
removes the dispatch between them and inlines the ASCII fast paths.

What the stub does not do: captures, calls, choice points, code blocks, LTM. Those stay in the
rx loop. There is no deoptimization: a stub has no effect but its return value, so a failing
stub is the same "no match" the ops would have produced.

Exit target: Armenian proxy a further -8% or better, and no regression on
`bench-grammar-parse-big` or the regex rows of `benchmarks/`.

**Stop rule.** If the first lowering (atoms, possessive atom runs and anchors) measures less
than -4% on the Armenian proxy, or regresses `bench-grammar-parse-big` or any regex row of
`benchmarks/` by more than 1% (Cranelift compile time on short runs counts), R2 stops there:
the stub code is removed again rather than kept behind its switch, and the ADR records the
measurement.

### D3. Stage R3 (decided later): whole programs

Lowering whole rx programs, with the backtrack stack, capture levels and rule calls in native
code, is not decided here. It is the version of ADR-0135 D8 that needs a frame-state story for
the backtrack stack. After R2, a new measurement decides it: if the rx loop is still the
largest block of a grammar workload, a follow-up ADR proposes it.

### D4. Relation to ADR-22739

ADR-22739 specializes routine bodies on observed types, with guards, frame-state maps and
deoptimization. rx programs have none of that problem: an rx op means the same thing on every
run, and the values it reads (characters, positions) have one type. So:

- **Shared**: the Cranelift engines and code memory (`vm_jit_engine`), the helper-call ABI and
  the hot-counter conventions, the off switch pattern (`MUTSU_RX_NATIVE=off`, alongside
  `MUTSU_SPEC_TIER`), the `MUTSU_VM_STATS` counter format.
- **Not shared**: type feedback, guards, frame-state maps and deopt. R2's stubs need none of
  them; building rx lowering on ADR-22739's specializer would add a dependency on its stages S2-S4
  for no gain.
- **Covered by ADR-22739, not here**: the grammar actions (16% of this benchmark) are ordinary
  method bodies, and the module's composition work runs ordinary code. Their gains come from that
  tier.

### D5. Measurement and testing

- `MUTSU_VM_STATS` gains rx lines: rule calls, ops per call by kind, regions compiled, stub
  entries, stub fails.
- `MUTSU_RX_CALL_PLAN=off` (R1) and `MUTSU_RX_NATIVE=off` (R2) each restore today's path, and
  are part of the compile-inputs environment fingerprint like the other tier switches.
- `MUTSU_RX_NATIVE=off` runs every program in the rx loop. CI runs `t/regex`, `t/grammar` and
  the whitelisted `roast/S05-*` both ways while R2 is new.
- `tests/regex_engine_corpus.rs` (ADR-0135 D6's successor) runs each corpus program with stubs
  forced on for every region, from the first entry.

## 3. Gain and cost

| stage | expected gain on the Armenian proxy | size | risk |
|---|---|---|---|
| R1 | -10% (half of ~26%, call path only) | ~400 lines, interpreter only | low: flags computed from the same resolution |
| R2 | -8% (half of the op dispatch left after R1) | ~1,500-2,000 lines: region marking, lowering of ~10 op kinds, stub cache | medium: Cranelift compile time on short runs (counter threshold), a second definition of "region" to keep in sync with the compiler |
| R3 | unknown; decided after R2 | 5k+ lines | high |

R1 and R2 together are about -18%: 2.81G → ~2.3G Ir. That does not reach rakupp on its own
(0.34 s against 0.61 s needs about -45%). The rest is outside the rx engine: actions (16%,
ADR-22739), LTM ranking (12%, its NFA runs), and the per-run composition of the language
mixins (13%, #22738).

## 4. Alternatives considered

- **R2 first, skipping R1.** Native stubs do not touch the call protocol, which is the larger
  half of the per-call cost.
- **Whole-program lowering now (R3).** It needs the backtrack stack, capture journal and frames
  in native code with a way back into the rx loop for code blocks and LTM. That is ADR-22739's
  frame-state problem in another engine, for a block that is under a third of the run.
- **Build on ADR-22739's specializer.** Its value is type feedback and deopt; rx ops need
  neither (D4).
- **A DFA for rules without code.** Raku rules call each other, capture, and use LTM; ADR-0135
  §5 rejected a regular-language engine and nothing here changes that.

## 5. Open questions

- R2's threshold and whether stubs are cached with precompiled modules. Not in these stages:
  stubs are per process, like the bytecode JIT's code.
- Whether R1's early first-character fail duplicates LTM gating for proto calls; R1 measures it
  and keeps only one.

## 6. Outcome (2026-12-19)

R1 landed as call plans (`src/runtime/regex/rx/rx_call_plan.rs`): each `Call` op of a compiled
program has a site id; an argument-less call whose callee its memoized candidates decide keeps
its target and whether the callee needs a binding window (no qq thunk, no captured declaring
scope), checked against `TOKEN_DEFS_GEN`, a token-capture epoch and the dispatch package.
`MUTSU_RX_CALL_PLAN=off` restores the old path; debug builds re-resolve every hit and compare.
The switch is not in the compile-inputs fingerprint: a plan changes no compiled bytecode.

Measured on the Armenian proxy (`fixed.raku`, callgrind, warm):

| | Ir | change |
|---|---|---|
| before (after PR 22756) | 2.809G | |
| rule dynvar table hashed with Fx | 2.792G | -0.6% |
| call plans | 2.704G | -3.1% |

The plan removes the target map probe (~91 Ir per call) and the window installs (~60 Ir), but
its own per-thread lookup costs ~71 Ir (borrow, epoch compare, cloning the target's `Arc`s), so a
call went from ~930 to ~820 Ir. That misses both R1 stop conditions (-5%, 650 Ir per call).
Per D1's stop rule R1 lands as it is and R2 is not started. What a further step would need is a
call protocol that does not hand an owned target back per call: the frame push, the
`rx_call_rule_frame` checks (~43 Ir) and the lookup together are most of what is left, and
moving them is the frame redesign that R3 would have been.

### 6.1 The early first-character fail (2026-12-19, later)

D1's early first-character fail (§5's open question) turned out to be the larger half. On the
proxy, 682k proto calls were ranked and 648k of them (95%) had no candidate that can begin at
the position, so each set up its window and frame only to rank to nothing. A plan now keeps a
window-free proto callee's NFA, and a call whose first-character gates admit no candidate fails
before anything is set up, when that is unobservable (no `$*` token parameter, no `:my $*x` of
the proto, no method wrap, no custom HOW). Debug builds check every such fail against the
ranking.

| | Ir | change |
|---|---|---|
| call plans (above) | 2.704G | |
| + early proto fail | 2.504G | -7.4% |

R1 as a whole is -10.9% against 2.809G, which meets its -10% target.

### 6.2 R2 is not started (2026-12-19)

After R1 the profile (2.504G) leaves R2 little to replace. The work a straight-line stub would
take over is atom tests and their dispatch: about 70k `Atom` ops, `rx_consume_atom` 83k calls
for 21M Ir and `rx_atom_run_plain` 10k calls for 7M. Removing all of it is about -1.5%, below
D2's -4% stop rule before any Cranelift compile time is paid. R2 is not started; the ~1,500-2,000
lines it needs are not worth that bound. The rx-side cost left is the LTM NFA runs (proto
ranking with candidates and `|` ordering, about 13%) and the code blocks the rules run (actions,
ADR-22739's scope).

