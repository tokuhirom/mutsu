# ADR-22200: A method's typed parameters are resolved once per routine

- **Status**: Accepted (maintainer decision 2026-12-25, after the fact: implemented, #22200 closed
  2026-12-14; proposed 2026-12-14)
- Related: #22200 (the carrier), #21074 (the benchmarks that found it),
  ADR-21102 (the same cache for a routine's return type, whose argument this
  extends), #17331 (the instance type-check memo).

## 1. Context

The fast method binder (`call_compiled_method_fast_in_unit`) checks each
typed parameter on every call. It first resolves the written constraint
(`resolved_param_constraint_cow`), then `type_matches_value_checked` builds
the instance memo's key (`type_matches_memo_key`), which re-reads the scope
to confirm that the name still means its own type
(`admitted_type_names_itself` → `type_name_binding_sym`). The memo then
answers in O(1), but the key costs a scope lookup each time. For a type a
module imported into its compunit lexicals, that lookup walks the
unit-lexical package chain: about 4.6k instructions per check in the
Grid-graph benchmark, where the parameter checks are ~5% of the search.

ADR-21102 settled the same problem for a routine's return type: a
compile-time flag says the spec names nothing an activation binds, and the
resolved spec and its memo key are cached on the routine, per registry
generation and declaring package. Its §2.2 argument is about the scope reads
resolution performs, not about return types as such.

## 2. Decision

1. **The flag.** The method compiler sets
   `CompiledCode::param_types_capture_free` when no parameter binds a name per
   activation (a type capture or a sigilless parameter, at any depth) and
   every typed, non-invocant parameter's constraint passes
   `Compiler::return_spec_capture_free` (ADR-21102 §2.1). A type-only
   parameter (`multi method m(Store)`) may name an enum value rather than a
   type, so it makes the flag `false`.
2. **The cache.** A flagged method body keeps a one-entry
   `ParamTypeCache`, keyed by registry write generation and owner class like
   `ReturnSpecCache`: for each parameter index, the resolved constraint and
   the instance memo's type key for it (`declared_type_memo_key`, `None` when
   the memo refuses the type). A registry write moves the generation and
   refills it.
3. **The check.** The fast binder reads the entry once per call. A
   parameter with a key binds against its resolved constraint, and when the
   memo admits the type, probes the memo with the stored key
   (`type_matches_keyed`) instead of rebuilding it. Everything else on the
   binder's path is unchanged: Proxy fetch, `PositionalBindFailover`,
   native-int wrapping, subsets, coercions and the error path.
4. **The cross-check.** A debug build compares every hit's resolved
   constraint with a fresh resolution, as ADR-21102 §3 does, so a resolution
   rule the cache does not know about fails in CI's debug jobs.

## 3. Consequences

- A capture-free method's typed-parameter check costs one lock per call and
  one memo probe per parameter, instead of a resolution and a scope read
  per parameter.
- One more serialized flag on `CompiledCode` (precomp format 111) and one
  more per-chunk side table invalidated by the registry generation.
- No behaviour change visible from Raku code, so no new divergence from
  rakudo.

## 4. Alternatives considered

- **Make the scope read itself cheaper.** The unit-lexical walk was trimmed
  (#22181), but the read is still a chain of hash probes per check; the
  answer only changes with the registry or the routine's scope, which the
  cache key already covers.
- **Resolve parameter types at compile time.** Rejected for the reason
  ADR-21102 §4 gives: the type may be declared later, stubbed or augmented.
- **Cover subs and the slow binder too.** Left out of this decision: the
  fast method binder is where the measured cost is. The same flag and cache
  can be added to `CompiledFunction` for subs later without changing this.
