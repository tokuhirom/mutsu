# ADR-22723: A grammar mixin resolves its rules as its own scopes plus its base grammar's answer

- **Status**: Accepted (2026-12-19); stopped after slice 1, close condition not met (see §6)
- **Date**: 2026-12-19
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22723](https://github.com/tokuhirom/mutsu/issues/22723)
- **Follows**: [ADR-22704](22704-share-ltm-nfas-between-sibling-mixins.md) (stopped at -3.8%)

## 1. Context

`G but R` creates a new package `M` whose MRO is `M`, then the scopes `R` brings, then `G`'s MRO.
Lingua::NumericWordForms builds one mixin per language (19). The base grammar `WordFormParser`
does `Roles::WordedNumberSpec` (135 rules, most of them protos such as `name_of_1`), and each
language role adds about 40 proto variants (`token name_of_1:sym<Armenian> { 'մեկ' }`). Anton's
Armenian benchmark tries the languages in turn.

Every regex memo in `src/runtime/regex/` is keyed by `(package, rule)`, so the first parse under
`M` resolves every rule it touches from scratch: it walks `M`'s whole MRO, clones it, and rebuilds
each base body's text, although only `M`'s own scopes differ from `G`.

Callgrind on `det.raku` (one Armenian parse, then the 17 other language mixins composed and tried
once), main with ADR-22704, 2.028G Ir in all:

| Per-`(M, rule)` work | Ir share | Where |
| --- | --- | --- |
| Static token resolution | ~7.1% | `resolve_token_patterns_static_in_pkg`: ~3,700 calls at ~39k Ir each (MRO clone, one scope walk per MRO entry, `extract_sym_adverb` / `replace_sym_assertions` on each body's text: 2.6% in `StrSearcher::new` alone) |
| Parsed candidate resolution | ~5.1% | `resolve_parsed_token_candidates_keyed`: parsing each candidate's text again for `M`, plan replay |
| Left-call graph | ~8% | 864 cone walks (18 mixins x 48 rules); most of their cost is the two rows above, reached through `rule_bodies` |
| Site NFA builds reaching an override | ~7% | 24 builds; their inner subrule resolutions are again the first row |

In `resolve_unqualified_token_patterns_in_pkg` an inherited entry's dispatch package is rewritten to
the queried package and its declaration package is kept; entries are deduplicated by candidate
identity (`None` for the plain rule, `Some(sym)` for a proto variant), the most derived first. So:

> `resolve(M, name)` = the entries of `M`'s own scopes, followed by `resolve(G, name)` with every
> dispatch package renamed `G -> M` and the identities the own scopes already gave removed.

The second part is the same for every sibling mixin and is already memoized for `G`.

A first draft of this ADR delegated whole analyses (left calls, NFAs) to the base when the rules
they reach are not defined by `M`. That does not apply here: every language role adds a variant
to about 40 protos that almost every structural rule reaches. Sharing has to happen per rule
resolution, not per analysis.

## 2. Decision

**D1. Own scopes.** For a package `M` that is a mixin or subclass of a grammar `B` (the first scope
of `M`'s MRO that is not one of `M`'s own composed scopes), `own_scopes(M)` are the MRO entries
before `B`. Computed once per package when its MRO is set.

**D2. Incremental static resolution.** `resolve_token_patterns_static_in_pkg(name, M)` for such an
`M` collects the entries of `own_scopes(M)` only, then appends `B`'s memoized list for `name`
(`RAW_TOKEN_CANDIDATES`, keyed `(B, name)`), renamed `B -> M` and filtered by the identities
already collected. Cost O(own scopes + entries) instead of O(MRO x scope work).

**D3. Shared parsed candidates.** A parsed candidate's pattern depends on its text and its
declaration package, not on the dispatch package. `TokenCandidates` for `M` reuses the parsed
`Arc<RegexPattern>` (and its plan inputs) of `B`'s entry with the same identity and declaration
package, and parses only the own-scope entries. The NFA builder and the left-call walk then see the
same pattern objects for every sibling.

**D4. Base lists survive a mixin.** Composing `M` registers definitions only in `M`'s own scopes,
yet bumps the global token generation, so `B`'s memo entry is stale when the next mixin asks for
it. An entry for `(B, name)` is stamped with `B`'s *MRO definition stamp*, the highest generation
at which a scope of `B`'s MRO registered a definition, and stays valid while that stamp is
unchanged. The stamp is updated in the registry's one insert function (so `augment`, `^add_method`
and runtime composition are covered), O(1) per registration plus O(packages whose MRO holds the
scope) at registration time, which a composition of a new package does not touch for `B`.

**D5. Safety net.** Debug builds also resolve every delegated `(M, name)` the old way and assert
the same list (patterns, packages, identities, in order). `MUTSU_MIXIN_DELEGATE=off` turns D2 to D4
off at run time; no compiled artifact depends on it.

## 3. Consequences

**Gain (estimate).** D2 removes most of the static-resolution row (~7%; what stays is the own-scope
walk and a list copy). D3 removes the re-parse part of the parsed-candidate row (~3 of its 5%). The
left-call and NFA rows shrink by the resolution they contain (~2 to 3%). Expected `det.raku`:
-9% to -13%, with the 10% close condition likely but not certain. On the full Armenian bench
(mutsu 0.61 s, rakudo 1.3 s, rakupp 0.34 s) that is about 0.54 s. **It does not by itself beat
rakupp**: matching itself (`rx_run_in`, `LtmNfa::run`, `memcpy` 6.6%, grapheme scans) is the rest
of the gap and needs its own issue.

**Cost.** Medium: the own-scope split, a renaming append over `RAW_TOKEN_CANDIDATES`, parsed-pattern
reuse in `TokenCandidates`, the MRO definition stamp. About 400 to 600 lines in
`src/runtime/regex/` and the token registry, in two slices.

**Risk.** A wrong split or a stale base list makes a mixin match with the wrong rule: a silent wrong
parse. Mitigations: D5 checks every delegated resolution in debug, and the gate runs t/grammar and
S05 under debug; the stamp sits in the single registration function; the dedup reuses the existing
identity rule rather than a second copy of it. Body-lexical rules (`lexical_tokens`) only apply to
a package's own scope, so they stay in the own-scope part.

## 4. Alternatives

- **Delegate whole analyses when their reach avoids the mixin's names** (this ADR's first draft):
  does not fire for the motivating program, whose roles add variants to nearly every reached proto.
- **Keep left-call memos across generations by deps** (ADR-22704 slice 3): measured worse
  (2.028G -> 2.052G); new keys dominate.
- **Per-package token generations** (ADR-22695): rejected; it keeps entries but shares nothing
  between packages. D4 is the narrow part of it that D2 needs.
- **Only make static resolution cheaper** (no MRO clone, `:sym<>` read from the registry key instead
  of rescanning body text): worth doing regardless, probably 2 to 3%; it can land first as an
  ordinary perf PR and makes D2's own-scope walk cheaper too.

## 5. Plan

1. D1, D2 and D4 for static resolution, with D5. Measure `det.raku`.
2. D3. Close-condition check.

Close condition (#22723): `det.raku` at least 10% below main at acceptance (callgrind, same
machine), identical output, and the full Armenian bench median of 3 runs not above main's.

## 6. Outcome (2026-12-19)

Slice 1 landed: D1, D2 and D4 for static resolution, with D5. Callgrind on `det.raku`, same
machine: 2.028G Ir (main at acceptance, with ADR-22704) -> 1.948G (-3.9%), and -7.6% against main
before ADR-22704 (2.108G). Output is identical; the D5 debug check never fired on `det.raku`,
t/grammar or t/regex. Static resolution fell from 161M to 77M Ir.

Two findings changed the plan:

- A mixin's internal MRO is not its base's MRO behind its own scopes: it lists the mixed-in role,
  then `Grammar` .. `Mu`, then the grammar and its roles, and the role again at the end. D1 splits
  after the package and the roles right after it, and the shared part is keyed by its scope list
  (deduplicated), not by a base class.
- The own scopes cannot be shared. Composing a language role re-runs the role it does
  (`Roles::WordedNumberSpec`, 135 rules) with the language role as composer, so every language
  role's scope holds its own copy of the base rules. A memo of the own part never hit, and the
  left-call graph (~7.7%) and the site NFA builds (~7.4%) are computed per copy. D3 would only
  save about 1%.

The close condition (10%) is not met and this ADR stops here. Removing the copies needs a change
to how role composition registers inherited rules, filed with its risks as #22738.
