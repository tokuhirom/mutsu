# ADR-22695: A fresh mixin type's tokens move only its own token generation

- **Status**: Rejected (2026-12-19): measured below its close condition before approval; see §6
- **Date**: 2026-12-19
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22695](https://github.com/tokuhirom/mutsu/issues/22695)
- **Related**: [#22676](https://github.com/tokuhirom/mutsu/issues/22676) (LTM ranking on the same
  benchmark), [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application
  benchmarks), [ADR-0125](0125-ltm-declarative-prefix-nfa.md) (the LTM NFA, one of the caches)

## 1. Context

`TOKEN_DEFS_GEN` (`src/runtime/regex_parse.rs`) is one process-wide counter. Every token, rule or
regex registration bumps it, and so does every other change to the token tables (a role's rule
composed into a class, `^add_method` of a regex, a lexical token binding, a compile-time
rollback). About 25 caches key their entries on it and drop them when it moves:

| cache (file) | keyed by |
| --- | --- |
| `REGEX_PARSE_CACHE`, tree plan (`regex_parse_ltm.rs`) | pattern text, current package |
| parsed token candidates, with and without args (`regex_token_resolve.rs`) | package, rule |
| rule call target (`rx/rx_call.rs`) | rule, package |
| call-graph cone, stable edges (`regex_call_graph.rs`) | package, rule |
| left-call graph / nullable (`regex_left_call_graph.rs`) | package, rule |
| LTM NFA slots, `|` roots, proto NFA (`regex_ltm_nfa.rs`, `regex_ltm_roots.rs`) | pattern or candidate list, package |
| prefilter slots (`regex_prefilter_memo.rs`) | pattern, package |
| string plan, scan parse (`regex_string_plan_memo.rs`, `regex_scan_parse_memo.rs`) | pattern, package |
| rule params, dynamic params, param body, qq thunks (`regex_rule_params.rs`, `regex_dynparams.rs`, `regex_ltm_param_body.rs`, `regex_qq_token_scope.rs`) | package, rule |
| rule definition file (`regex_rule_def_file.rs`) | package, rule |
| grammar dynamic-variable declarations (`methods_grammar.rs`) | package |
| proto-variant index (`proto_variant_index.rs`) | none (all keys) |

Anton's Armenian-number-parsing (#21074) calls `from-numeric-word-form` on 45 strings. The module
tries the languages one by one, and for each builds `WordFormParser but %langToRole{$lang}`: 19
mixin types, created on first use while the program is already parsing. Composing one registers a
few hundred tokens under the new type (`WordFormParser+{…Armenian…}::numeric-word-form` and so
on), 5,383 registrations in all. Each composition therefore throws away every cached parse,
candidate list, NFA and call graph of every grammar, though none of them can see the new type's
tokens.

### Measured (main after #22688, profiling build, callgrind)

- 43 LTM NFA builds in a run, 21 of them under generations that were dropped before the run
  reached its last one (an env-gated trace, not committed).
- The same script with all 19 mixin types created first (`quietly { from-numeric-word-form('qqqzzz') }`
  before the loop): warm-up 1.24G (of which 0.41G is loading the module), steady-state work
  2.85G. The original run is 4.38 to 4.66G over four runs, 0.3 to 0.6G more than warm-up plus
  steady state. That difference is the work redone under generations that a later composition
  dropped. (The run is not deterministic: the language order comes from a hash, about ±6%.)
- The proto-variant index, rebuilt from all keys once per generation (about 256M), is the one
  cache not keyed by a package. It is made incremental without this ADR (slice 1 below).

### Why a fresh mixin type is safe to treat apart

A token key registered under package `P` is seen only by a lookup whose walk includes `P`: `P`'s
own lookups and those of types that inherit from `P` or compose it. A qualified call `<P::name>`
could also see it, but a mixin type's name contains `+{`, which a subrule name cannot spell, and a
computed name `<::(…)>` is never cached (the NFA puts a fate there, the matcher resolves it per
call). While `ensure_mixin_class_with_args` composes a type that did not exist before, no other
type can have `P` in its MRO yet: the type is not returned to user code until the composition
ends.

## 2. Decision

### D1. The token generation is read per package

`token_generation(pkg) = GLOBAL + LOCAL[pkg]`, where `GLOBAL` is today's counter and `LOCAL` is a
thread-local table indexed by the package symbol's id (0 for every package that never had a
local bump). A cache whose entries are keyed by a package keys them on
`token_generation(that package)` instead of `GLOBAL`. Both terms only grow, so the sum moves
whenever either does. A cache that keeps one generation for its whole map (`STABLE_EDGES`, the
call-graph cones) keeps it per entry instead.

### D2. A fresh mixin type's composition bumps only its own generation

While `ensure_mixin_class_with_args` composes a type that was not registered before (not the
`recomposed` path), every token-table change made for that type bumps `LOCAL[type]` and `ANY`
(D3) instead of `GLOBAL`. The scope is a guard held for the composition only. Everything else
bumps `GLOBAL` as today: every other registration, a later `^add_method` on the mixin type, a
change made under the guard to another package, and the replay of world tokens in other threads
(`world_tokens.rs`, which keeps bumping `GLOBAL` of the replaying thread).

### D3. A cache that is not keyed by one package reads `ANY`

`ANY = GLOBAL + (thread-local sum of all local bumps)`. It moves exactly when `GLOBAL` moves
today, so a cache on `ANY` behaves as it does now. Every read site is classified in the slice
that moves it: keyed by a package only when its answer is a function of that package's MRO and
the global tables. A site that also consults the executing routine's package, a lexical token
scope or another package by name stays on `ANY`.

### D4. A kill switch

`MUTSU_TOKEN_GEN_LOCAL=off` makes D2 bump `GLOBAL`, which restores today's behavior exactly. It
is part of the compile-input fingerprint like the other `MUTSU_*` switches that change cached
results.

### D5. A debug check against the global generation

In a debug build, each package-keyed cache also records the `ANY` value its entry was stored
under. A hit that the global scheme would have rejected (the entry's `ANY` is older than the
current one, while its package generation still matches) recomputes the answer uncached and
`debug_assert!`s that it equals the cached one. The comparison uses each cache's own equality: the
candidate list (keys and declaration orders), the call target, the stable-edge verdict, the rule
params, the parse tree. For the caches whose entries have no cheap equality (an LTM NFA, a
prefilter), it compares a summary instead (an NFA's node count and the ends it reaches on the
subject being measured; a prefilter's first-set). So any test that composes a mixin type between
two parses checks every reuse that D2 allows. Release builds pay nothing. This follows the
stored-rule-plan check (`verify_stored_rule_plan`), which also recomputes in debug builds.

### Measurement and close condition

Armenian-number-parsing, median of 3 callgrind runs, both binaries warmed right before each run:
at least 7% fewer instructions than the base with the incremental proto index, identical output.
No regression in `t/regex`, `t/grammar` and roast S05. Other benchmarks: a generation read costs
one thread-local probe (a few instructions); Grid-graph and the rakupp `regex` / `grammar-*`
kernels are checked for a regression above noise.

### Slices

1. The proto-variant index is updated by the keys that were added, changed or removed instead of
   rebuilt (no generation change; its own PR). Warm-up part of the benchmark 1.24G -> 1.03G.
2. `token_generation(pkg)` and `ANY` with every read site on `ANY` and every bump on `GLOBAL`: no
   behavior change, a unit test that the sums move together.
3. D2's composition guard and the kill switch, and the package-keyed sites moved to
   `token_generation(pkg)` one file at a time, each with D5's debug check for that cache and a
   test that composes a mixin type between two parses of another grammar and checks both parse as
   before.

## 3. Consequences

- A program that composes grammar mixin types while parsing (Lingua::NumericWordForms,
  `G but R` in a loop's first iteration) keeps its other grammars' caches.
- Every generation read becomes a thread-local load and an indexed read instead of one atomic
  load. The read sites are not in per-character loops (they are on rule resolution and pattern
  setup), so this is expected to be below noise.
- The rule "any token change invalidates everything" gets one exception whose soundness rests on
  §1's argument. A read site misclassified as package-keyed would return a stale answer for a
  lookup that can see the new type's tokens. The classification is reviewed per site in slice 3,
  D5's debug check catches a stale reuse in any test that exercises it, and the kill switch turns
  the exception off.

## 4. Alternatives considered

- **A per-package generation for every package, with an MRO dependency graph.** A declaration in
  `Base` would bump `Base` and every type that inherits from it. More general (a grammar declared
  at run time would not invalidate unrelated grammars either), but needs the dependency graph
  kept exact under augment, `^add_parent`, lexical packages and EVAL. Not needed for the measured
  case; can extend D2 later.
- **Do not copy a role's rules into the mixin type; look them up through the role.** Changes how
  role composition models methods (Rakudo copies them into the type's method table too) and
  every lookup walk. Far larger than the problem.
- **Bump once per composition instead of once per token.** The cost is the number of distinct
  generations a cache sees, not the number of bumps: 19 compositions still drop everything 19
  times.
- **Purge only the new type's entries at the end of the composition.** The caches are
  thread-local in about 25 places and some live inside each pattern (`PatternEngineCaches`), so
  there is no list to purge from.

## 5. Open questions

- Whether a grammar declared by `EVAL` at run time (another way to add tokens mid-run) is common
  enough to extend D2 to it. Not seen in the benchmarks.

## 6. Outcome (2026-12-19)

Slice 1 (the incremental proto-variant index, PR 22699) landed. Slices 2 and 3 were prototyped on
branch `perf/22695-token-generation-reads` (not merged) and measured before approval:

- The full Armenian bench is not a usable A/B: which languages the detector tries follows hash
  order, so one binary runs 4.2G to 5.1G instructions. A deterministic stand-in parses an Armenian
  number, then composes each of the 17 other language mixins in turn: 2.02G instructions.
- In that script, after slice 1, every one of the 36 LTM NFA builds is the first one for its
  language mixin. No NFA is rebuilt because a later mixin bumped the global generation.
- An unsafe upper bound (every token change local, and the whole-table generation ignoring local
  changes) saves 3% to 6% there. The real bench composes fewer mixins per parse, so its share is
  smaller. The close condition (7% on Armenian) is out of reach.
- Most of the 3,129 token registrations are made by each language role's own body, run on the
  value-mixin path after the mixin's composition has ended. A role is reachable by name, so there
  is no simple condition under which its changes are local.

What does cost is that each mixin of the same base grammar redoes the same analysis: the left
call graph (6.4% of the script), NFA builds (5.9%) and proto ranking (13%). That is a separate
issue.

