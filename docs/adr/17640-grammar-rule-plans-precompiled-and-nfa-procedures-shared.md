# ADR-17640: A grammar's rule plans are precompiled with their resolution inputs, and LTM procedures are built once and shared

- **Status**: Accepted (maintainer decision 2026-12-13; proposed 2026-12-13). Q1 is decided as
  recommended: the acceptance condition is rakudo's ratio, and 25% stays a stretch goal.
  Amendment 1 (§7, accepted 2026-12-13 by maintainer decision) corrects §1's cost split (the two blocks overlap, and the
  per-body figure is wrong) and reorders §2.5.

## 1. Context

Issue #17640 measures a grammar's first parse against its steady-state parse. The goal is to bring
the one-time overhead under 25% of a steady parse. The workload is CSS::Module 0.7.8's CSS3 grammar
on a four-rule stylesheet, with `MUTSU_JIT=off` and callgrind collecting only inside `grammar_parse`.
On `main` after #18671, #20331 and #21591 (both sides built from `af9e29d15`):

| | Ir |
| --- | ---: |
| one parse in a fresh process | 375.8M |
| steady-state parse | 155.2M |
| first-parse extra | 220.6M (142%) |

The goal needs about 39M, so roughly five sixths of the extra has to go. The bounded slices have
removed what was pure waste. #21591, for example, removed a source-tree parse that was always
thrown away. What is left is the one-time work itself, in two blocks of about the same size. Each
one is flat in the profile, with no single entry worth a slice:

1. **Rule plans, ~70M plus resolution.** On a parse-cache miss, `parse_candidate_in_pkg` runs the
   established regex parser (`RegexParser::parse_regex_uncached`) over each rule body's text. That
   is ~375 bodies here. The result is memoized in `REGEX_PARSE_CACHE`, keyed by
   `(package, pattern text)` and invalidated by `TOKEN_DEFS_GEN`. Nothing survives the process,
   although the module that declares the grammar is precompiled (ADR-11756, ADR-12026). Its
   bytecode is cached; the regex plans its rules compile to are rebuilt on every run.
2. **LTM NFAs, ~134M inclusive.** Each LTM root, which is a proto (13 here), an alternation (40)
   or a declarative-prefix measurement, gets its own `NfaBuilder`. Every builder inlines the
   procedure of every rule it reaches (`NfaBuilder::procedure`, memoized only inside one builder).
   This run built 472 procedure bodies. A rule reached from several roots is built once per root,
   at about 285K Ir per body.

Rakudo does (1) when it compiles the grammar, and the precomp file keeps the result. It does (2)
lazily at run time as well: a protoregex NFA is merged from the precompiled per-regex NFAs
(`mergesubrule`) the first time the proto is entered. Its first parse here is 0.37 s against
0.18 s steady, a first-parse extra of about 105%. So **closing #17640 as written needs mutsu to beat
rakudo's own first-parse ratio**, which only caching (2) as well can do. See §6, Q1.

### What a rule plan depends on

A static rule body's plan (`RegexPattern`) is a function of its text, its flags and a small set of
runtime questions. `RegexParser` already funnels most of them through named methods:

- `package_sym()`: the package the body is parsed in. `parse_candidate_in_pkg` uses the
  **dispatch** package, so an inherited rule called through a subclass grammar is parsed under the
  subclass;
- `grammar_defines_token(name)`, `grammar_defines_token_or_proto(name)`,
  `grammar_overrides_builtin(name)`: whether a `<name>` is a grammar rule or a builtin;
- `token_class_fold(name)` (`regex_parse_charclass.rs`): folds a `<+name>` / `<-name>` class whose
  candidates are character classes into inline alternatives, reading their pattern texts through
  `resolve_token_patterns_static_in_pkg`;
- the interpolation questions (`regex_value_var`, `regex_qq_interp_atom`, variable reads). A static
  pattern (`regex_pattern_is_static`) never asks them.

A plan also holds values that only mean something in one process. `code_cache_id` is minted from
`next_instance_id`, and code bodies are shared through `Arc`.

## 2. Decision

### 2.1 A rule plan records the questions its parse asked

Every runtime question a static rule parse asks goes through one recorder, `PlanInputs`. It is the
regex counterpart of ADR-11756's `CompileInputs`. Each entry is a question and its answer:
`package -> CSS::Module::CSS3`, `grammar_defines_token("ws") -> true`,
`overrides_builtin("alpha") -> false`, and
`token_class_fold("nmchar") -> <digest of the candidate pattern texts and their declaring packages>`.
A plan is reused only if asking every recorded question again gives the same answers. This is
dependency tracking, not a hand-maintained key: a rule added in a subclass, an `augment` or a
mixin changes an answer and rejects the plan. One that does not change an answer cannot change the
parse.

The package itself is not a question. Only what the parse asked *about* it is. So a plan parsed
under the grammar that declares a rule is valid under a subclass grammar whenever the subclass
gives the same answers, and one stored plan serves every package that agrees with it (§2.2). If a
plan has to embed the package (a symbol that names it in the pattern), the parse records
`package -> P` as a question as well, and that plan is valid only under `P`.

A pattern that is not static, or whose parse asks an unrecorded question, is never cached. The
recorder marks the parse uncacheable when the parse reaches `rt()` outside the recorded methods.
Uncacheable is always a correct answer.

### 2.2 The plans are built at precompile time and stored in the declaring module's entry

When a module is precompiled, after its mainline has registered, a pass parses every static rule
body the module **declares**, under the grammar that declares it. Each plan and its `PlanInputs` log
go into a new section of that module's precomp entry. One plan is stored per declaration, not one
per grammar that inherits it (§6, Q3 explains the size estimate behind this). A body that fails to
parse is skipped: the error stays where it is today, at the first match.

Inherited rules are covered by the declaring module's entry. `parse_candidate_in_pkg` parses an
inherited rule under the dispatch (subclass) package. On that miss, the cache re-asks the
declaration's recorded questions in the subclass package. If the answers agree, the stored plan is
used there too. If they do not (the subclass overrides a rule the body names, say), the rule is
parsed as today and memoized per process.

On a precomp hit, the section is decoded lazily, like routine bodies (ADR-12026 §2.2). The first
`parse_regex` miss for a `(package, text)` the section holds re-asks the recorded questions. If
every answer holds, it installs the decoded plan into `REGEX_PARSE_CACHE` instead of parsing.
Otherwise it parses as today. So the cache sits behind the existing per-process memo and changes
nothing above it.

Rakudo does the same work at the same time: it compiles each regex when it compiles the grammar.
The pass parses only what the module declares or inherits. It runs no user code, because a static
pattern's parse runs none.

### 2.3 The serialized plan follows ADR-11756's rules

- Plain data (`RegexToken`, `RegexAtom`, quantifiers, char classes) is encoded by derive, as the
  compiled section is.
- `Symbol`s go through the entry's string table.
- Process-local identity is not serialized. `code_cache_id` is minted again on decode, and an
  `Arc`-shared code body is encoded once and shared again.
- Runtime caches on the pattern (`engine().ltm_nfa`, `derived`) are skipped and start empty.
- `MUTSU_PRECOMP_VERIFY=1` parses anyway on a hit and compares the fresh plan with the decoded one,
  byte for byte, as §2.5 there requires. A mismatch exits 70, like a compiled-section mismatch.

**Where verify runs.** The nightly `precomp-verify` job (`.github/workflows/stress.yml`) already runs
all of `t/` and the whole roast whitelist with `MUTSU_PRECOMP_VERIFY=1` over one shared cache that
starts empty. That covers the plans of every grammar in those suites with no change. Two additions
cover grammars large enough to exercise inheritance and the class fold:

- a step in the same job that runs the test suites of a fixed set of grammar-heavy distributions
  under verify: CSS::Module (the #17640 workload: 28 grammars, 973 rule declarations, inherited
  through `also is` across modules) and JSON::Tiny (a small grammar with protos, the shape of
  `bench-grammar-json-tiny`). The list lives in one file next to the job and is pinned by
  distribution version, as the ecosystem sweep pins it. A distribution where a plan-cache bug is
  ever found is added to it;
- in the PR that lands slice 3, a manual run of the same step, quoted in the PR body.

The per-PR CI jobs keep verify off, as today. A verify failure is a wrong answer, so the nightly
failure path already reports it to a person (the `ci:stress` tracking issue).

### 2.4 An LTM procedure is built once per (rule, package, `:i`, generation) and shared

`NfaBuilder::procedure`'s memo moves out of the builder into a per-thread table keyed by
`(rule, dispatch package, ignore_case)`. A procedure becomes its own NFA fragment
(`Arc<NfaProcedure>`). `NfaNode::Call` refers to a fragment instead of a node index in the caller's
arena, and the simulation steps into the fragment and back. Recursive calls refer to the entry
before its body is built, as they do today. Every LTM root then reuses the fragments the roots
before it built. This is rakudo's shape too: a protoregex NFA merges per-regex NFAs and does not
re-derive them.

**Threads.** The table is a `thread_local!`, like every cache it sits next to (`REGEX_PARSE_CACHE`,
`PARSED_TOKEN_CANDIDATES`, `RAW_TOKEN_CANDIDATES`). A fragment is immutable once built and held by
`Arc`, so a root NFA that refers to it can still move between threads, as root NFAs already do
through the `LtmNfaSlots` on a shared `RegexPattern`. No lock is added. A grammar
used from N threads builds its procedures at most N times. That is a bounded cost, and it keeps
lock traffic off the match path. A shared table can replace it later if a measurement shows that
matters.

**Generations.** The table stores the `TOKEN_DEFS_GEN` it was filled under, once for the whole
table. A lookup under a newer generation clears the whole table before it builds anything. No
entry from an older generation is ever read, and stale fragments are freed as soon as the last root
NFA that refers to them goes. Root NFAs are already dropped by generation
(`regex_ltm_nfa::cached_ltm_nfa`). Clearing everything at once matches how the generation is used:
it moves when any token is registered, which in practice happens in bursts while modules load,
not during a parse.

**Steady-state cost, as a number.** A call into another fragment must not slow the match. The
acceptance threshold for slice 2 is measured with `scripts/bench-det.sh`, in both lanes
(`MUTSU_JIT=off` and `+jit`), on `bench-grammar-parse.raku`, `bench-grammar-parse-big.raku`,
`bench-grammar-parse-deep.raku` and `bench-grammar-json-tiny.raku`, plus the #17640 workload's
steady parse (three parses minus one). No row may grow by more than **1.0%** in instructions or
allocations against same-session `main`. 1% is three times the run-to-run variation the skill
records for these series (0.01-0.3%), so a real regression shows and noise does not. A slice that
misses it is reworked or reverted, not landed with a note.

This part needs no precomp, and it removes the duplicated procedure builds in every process,
including EVAL'd and unprecompiled grammars. Whether fragments are persisted as well is decided
by measurement after §2.1-2.4 land (§6, Q2).

### 2.5 Order and acceptance

1. `PlanInputs`, with the recorder wired in and asserted complete under the verify mode. This
   changes no behaviour.
2. Shared LTM procedures (§2.4). Measured alone on the #17640 workload.
3. Plan serialization and the precompile pass (§2.2-2.3).
4. Re-measure. If the goal is still not met, decide Q2.

Each slice states its callgrind numbers against the same-session `main`, per the `perf-tuning`
skill. #17640 closes only on its stated goal.

## 3. Consequences

- The first parse of a precompiled grammar no longer pays its rule parses (~70M plus the
  resolution around them here). Shared procedures remove the duplicated part of the NFA build in
  every process.
- A precomp entry grows by the serialized plans of the module's grammars. The binary-mtime stamp
  still discards every entry on rebuild, so the format needs no versioning.
- Precompiling a grammar module costs one more parse pass. It is paid once per module and binary.
- The recorder becomes a constraint on the regex parser. A new runtime question has to go through
  it, or the parse is uncacheable. The verify mode catches one that does neither.
- The NFA simulation gains a call into another fragment. It must not cost the steady-state match
  anything measurable. Slice 2 measures `bench-grammar-parse` before and after.

## 4. Alternatives considered

- **Key a cached plan by text, package and `TOKEN_DEFS_GEN`.** The generation is a process-local
  counter, bumped on every token registration. It means nothing in another process, so this keys
  nothing.
- **Make the parse context-free and resolve names at match time.** The tree path (`RegexTree`)
  started out this way, and `lower_execution` still declines every bare `<name>` because spelling
  alone cannot tell a rule from a builtin. Moving every resolution to match time rewrites the
  established parser and the matcher together, for the same result the recorder gets by observing
  the questions.
- **Write plans back into the cache lazily at run time.** This would cover only rules actually
  used, but then a run of the program writes to a module's precomp entry. That adds cross-process
  races and a writer on the load path that ADR-16451's repository layout does not have. The eager
  pass writes only when the module is precompiled, as everything else in the entry is written.
- **Cache whole root NFAs instead of procedures.** A root's NFA depends on every rule it reaches,
  across modules, so its validity is the union of all their inputs. Procedures share across roots,
  and their inputs are one rule's.
- **Lower the goal to rakudo's ratio.** That is the maintainer's decision, not this ADR's (§6, Q1).

## 5. Out of scope

- The steady-state parse (~155M here). #17640 measures only the one-time part.
- Dynamic patterns (interpolation, `<$var>`, `<{ ... }>`). They stay on today's per-value caches.
- The JIT's compiled regex code.

## 6. Open questions

- **Q1 (maintainer).** #17640's goal of under 25% is stricter than rakudo's own ~105% on the same
  workload. **Recommended:** the acceptance condition becomes rakudo's ratio. #17640 closes when
  mutsu's first-parse extra, as a share of its own steady parse, is at or below rakudo's on the
  same workload, measured in the same session (about 105% today). The 25% stays in the issue as a
  stretch goal, and Q2 is decided against it after the issue closes. **Decided** (maintainer,
  2026-12-13): as recommended.
- **Q2.** If the goal stands after §2.5 step 3, are LTM procedures persisted in the precomp entry
  too? Their inputs are the plans' inputs plus the candidate lists they resolved. The recorder
  extends to them the same way.
- **Q3 (decided by the estimate below; kept here for the record).** Should the precompile pass
  parse every inherited rule under each subclass grammar, or store one plan per declaration?
  The estimate, on the #17640 closure: CSS::Module and its six dependencies have 45 precomp
  entries totalling 3.57 MB (0.77 MB of AST sections, 2.80 MB of compiled sections). They declare
  973 rules across 28 grammars. A plan is a lowered form of the rule's source tree, which the AST
  section already holds. So a plan is expected to cost about what its share of the AST section does:
  roughly 0.5-1 KB, or 0.5-1 MB for one plan per declaration (+14-28%). Storing every inherited rule
  under each composite grammar multiplies that by how many grammars see each rule. CSS3 alone
  reaches ~375 bodies, and the four composite grammars (CSS1, CSS2.1, CSS3, SVG) each see a few
  hundred, so it adds about 3-5x more for no extra hits: the stored plan is valid under a subclass
  whenever its recorded answers agree (§2.1). §2.2 therefore stores one plan per declaration.
  Slice 3 measures the real section size and reports it against this estimate. If it is more than
  twice the estimate, the encoding is revisited before landing.

## 7. Amendments

### Amendment 1 (accepted 2026-12-13, maintainer decision): the "LTM NFA" block is mostly rule parsing

**What was wrong.** §1's two blocks overlap. The ~134M counted under LTM NFAs included the
rule-body parses that the NFA-adjacent call resolution triggers, which block 1 counts as well.
The "285K Ir per body" figure divided that inclusive total by the 472 bodies built; the builder's
own work (`NfaBuilder` self cost) is about 1M in all, or about 2K per body.

**The split that does add up.** Same workload and build as §1 (`af9e29d15` plus #21591,
`MUTSU_JIT=off`, callgrind collecting inside `grammar_parse`, one parse). Every row below is a
callgrind inclusive cost, chosen so that no row contains another, except the last, which is the
remainder. Each measured row is the same in the one-parse and three-parse runs to within 3%, so it
is one-time work:

| one-time cost, non-overlapping | Ir |
| --- | ---: |
| rule-body parsing: `parse_candidate_in_pkg` (of which `parse_regex_uncached` 70.8M) | 82.3M |
| call resolution around it: `resolve_call_target` minus the parses it reaches | 22.3M |
| ASCII fast-path sets: `RxProgram::ascii_set` (773 sets, 759 single literals) | 31.1M |
| LTM NFA build: `build_alternation` + `build_proto` (incl. `LtmNfa::new` 15.2M) | 40.0M |
| not attributed to one entry (program compilation, allocator, the rest) | 44.9M |
| **first-parse extra** | **220.6M** |

All 82.3M of parsing is reached through `resolve_call_target`
(`call_target_from_candidates` -> `left_cone_is_acyclic` -> `resolve_parsed_token_candidates_in_pkg`
for 69.5M, `parsed_subrule_candidates` for the rest), not through the NFA builder. The parses are
memoized in `REGEX_PARSE_CACHE` already and happen once per process whichever caller asks first, so
sharing procedures between roots (§2.4) does not remove them. §2.4 can remove only the duplicated
part of the 40.0M build.

**Outlook against Q1.** The acceptance condition is rakudo's ratio, about 105% of a steady parse
(~155M). Step 1 below brings the extra to about 193M (124%). Plan precompile (§2.2-2.3) removes the
82.3M of parsing, leaving about 111M (~72%), below rakudo's ratio without §2.4. Loading the stored
plans costs something, and part of the 22.3M of resolution may or may not go with the parses, so
the re-measure in step 4 decides; the arithmetic leaves about 50M of headroom.

**Order.** This changes neither the decision of §2.1-2.4 nor Q1, only what each part is expected
to buy, and so the order of §2.5:

1. Share the probed ASCII sets of atoms whose answer depends only on the atom and `:ignorecase`
   (literals, `.`, `\n`, `\N`), per thread. A bounded slice outside this ADR's design; the sets
   stay `match_consuming_atom`'s own answers (ADR-0135 D4). Measured on branch
   `perf/17640-shared-literal-ascii-sets` (#21732): `ascii_set` 31.1M to 3.7M, first-parse extra
   220.6M to about 193M.
2. `PlanInputs` (§2.1), unchanged.
3. Plan serialization and the precompile pass (§2.2-2.3). This is now the main lever.
4. Re-measure, then decide §2.4 by the criterion below, and Q2 on the new numbers.

§2-§6 refer to slices by their original §2.5 numbers. Read "slice 2" there as **shared LTM
procedures (§2.4)** and "slice 3" as **plan serialization and the precompile pass (§2.2-2.3)**,
whatever position they now take.

**When §2.4 lands.** Its implementation lands only if the duplicated procedure builds are worth at
least 5% of the first-parse extra measured in step 4. Measured on the same workload and build:

- make the body build one non-inlined function (`NfaBuilder::build_procedure_body`, marked
  `#[inline(never)]`), so callgrind reports its call count `B` and inclusive cost `C`;
- count the distinct `(rule, dispatch package, ignore_case)` keys `K` it is called with, from the
  same run (a debug-build counter, or `B` on a run with §2.4's shared table enabled);
- the duplicated cost is `C * (B - K) / B`. That assumes every body costs the same; when the
  result is near 5%, count only the repeat builds (the calls after a key's first) and their cost
  directly instead.

If that is under 5%, §2.4 stays decided but unimplemented. If it lands, §2.4's steady-state
threshold applies unchanged.
