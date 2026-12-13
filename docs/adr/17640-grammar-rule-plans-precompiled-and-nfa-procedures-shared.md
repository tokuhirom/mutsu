# ADR-17640: A grammar's rule plans are precompiled with their resolution inputs, and LTM procedures are built once and shared

- **Status**: Proposed (2026-12-13)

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

A pattern that is not static, or whose parse asks an unrecorded question, is never cached. The
recorder marks the parse uncacheable when the parse reaches `rt()` outside the recorded methods.
Uncacheable is always a correct answer.

### 2.2 The plans are built at precompile time and stored in the declaring module's entry

When a module is precompiled, after its mainline has registered, a pass parses every static rule
body visible from each grammar the module declares. It walks the grammar's MRO, so the rules it
inherits through `is`/`also is` from other modules are included, and each is parsed under that
grammar's package, the one `parse_candidate_in_pkg` will use. Each plan and its `PlanInputs` log go
into a new section of the module's precomp entry. A body that fails to parse is skipped: the error
stays where it is today, at the first match.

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
- `MUTSU_PRECOMP_VERIFY=1` parses anyway on a hit and compares the result with the decoded plan,
  as §2.5 there requires.

### 2.4 An LTM procedure is built once per (rule, package, `:i`, generation) and shared

`NfaBuilder::procedure`'s memo moves out of the builder into a process-wide table keyed by
`(rule, dispatch package, ignore_case, TOKEN_DEFS_GEN)`. A procedure becomes its own NFA fragment
(`Arc<NfaProcedure>`). `NfaNode::Call` refers to a fragment instead of a node index in the caller's
arena, and the simulation steps into the fragment and back. Recursive calls refer to the entry
before its body is built, as they do today. Every LTM root then reuses the fragments the roots
before it built. This is rakudo's shape too: a protoregex NFA merges per-regex NFAs and does not
re-derive them.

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
  workload. Keep it, which commits to Q2, or restate it as a ratio against rakudo's first-parse
  extra?
- **Q2.** If the goal stands after §2.5 step 3, are LTM procedures persisted in the precomp entry
  too? Their inputs are the plans' inputs plus the candidate lists they resolved. The recorder
  extends to them the same way.
- **Q3.** Should the precompile pass parse every inherited rule under each subclass grammar,
  or only rules the subclass reaches from its own rules and `TOP`? The first is simpler. The
  second keeps entries small for a large grammar that is subclassed many times.
