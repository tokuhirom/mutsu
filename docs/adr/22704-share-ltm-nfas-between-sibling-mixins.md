# ADR-22704: Share LTM NFAs between mixins of the same grammar

- **Status**: Accepted (2026-12-19); stopped after slice 2, close condition not met (see §6)
- **Date**: 2026-12-19
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22704](https://github.com/tokuhirom/mutsu/issues/22704)
- **Related**: [ADR-0125](0125-ltm-declarative-prefix-nfa.md) (the LTM NFA),
  [ADR-17640](17640-grammar-rule-plans-precompiled-and-nfa-procedures-shared.md) (recorded plan
  inputs, the model for the dependency check here; §2.4 shares LTM procedures per package), [ADR-22695](22695-token-generation-per-package.md) (rejected: per-package
  token generations), [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's
  application benchmarks)

## 1. Context

A grammar call ranks alternatives and proto candidates by their declarative prefixes, with an NFA
per alternation site (`ltm_nfa_for`, kept in the site's `LtmNfaSlots`) and one per proto
(`TokenCandidates::proto_nfa`). An NFA is built for the package the call is looked up in, and that
package is baked into the NFA: a `Leaf`, `WsLead` or `DynCall` node carries the `pkg` its atom is
matched in, and inlined procedures are keyed by `(rule, pkg)`.

`Lingua::NumericWordForms` (Anton's Armenian benchmark) builds 19 mixins of one grammar,
`WordFormParser but Roles::<Lang>::WordedNumberSpec`. Every mixin builds every NFA again, although
a rule the role does not override resolves to the same definitions in all of them. Measured on a
profiling build of main after #22704's first change (PR for "keep candidate lists and proto NFAs
across unrelated token changes"):

| run | Ir | `NfaBuilder::build` (site NFAs) |
|---|---|---|
| `det.raku` (in #22704: Armenian parses between 17 other mixins' compositions) | 2.04G | 116M, 36 builds, each the first for its mixin |
| full Armenian bench (varies 4.2G to 5.1G by which languages the detector tries) | ~4.2G | ~300M, 52 to 72 builds |

ADR-17640 §2.4 decided to share LTM procedures between roots, keyed by `(rule, package, :i)`, and
left it unimplemented until the duplicated builds are worth it. Its key still names the package, so
it shares nothing between mixins: every mixin is a new package.

The proto NFAs are no longer rebuilt within one mixin (the first change), but they are still built
once per mixin, as are the left-call-graph verdicts (`left_calls_of_pattern` 125M in `det.raku`).

## 2. Decision

**D1. An NFA names the package it runs for, not the one it was built for.** A node whose `pkg` is
the build's root package stores `PkgRef::Run` instead; one whose `pkg` differs (a candidate
declared in a parent, matched in its declaring package) keeps the concrete symbol.
`LtmNfa::run` takes the run package and resolves `PkgRef::Run` against it. Procedures keyed by
`(rule, pkg)` key the root package as `Run` too.

**D2. An NFA records what its build asked, relative to the root package.** This extends the
dependency list of the first change (`regex_ltm_nfa_deps`) from proto NFAs to site NFAs. A question
asked about the root package is stored as asked about `Run`. Candidate answers are stored as their
content (the raw candidate list: pattern text, packages with the root replaced by `Run`, `:sym`
key, and the parse's recorded plan inputs) rather than by identity, since a sibling mixin resolves
its own `TokenCandidates` objects.

**D3. A site's slots are tried for a sibling.** On a miss for package `P`, `ltm_nfa_for` replays
the dependency list of each NFA already in the site's slots for another package, with `Run = P`. If
one holds, that NFA is stored for `P` too (the same `Arc`) and used. The same holds for a proto NFA,
looked up in a per-proto table keyed by the proto's name and its candidates' content. The left-call
verdicts move to per-entry dependency lists in the same way.

**D4. Debug builds check every shared NFA.** When an NFA is reused for a package it was not built
for, a debug build builds it for that package and compares the two (node kinds, starts, roots,
with `Run` resolved), like ADR-22594's and ADR-17640's cross-checks. The gate and CI run debug
builds, so a missed dependency fails a test rather than a parse.

**D5. Kill switch.** `MUTSU_LTM_SHARE=off` restores per-package builds, as an environment input of
the compile fingerprint like the other switches.

## 3. Consequences

**Gain.** Site NFAs, proto NFAs and left-call verdicts are built once per grammar plus once per
role that overrides something they reach. In `det.raku` that removes about 35 of 36 site builds
(~110M, 5%) and most of the left-call work (~100M, 5%). In the full Armenian bench the site NFAs
alone are about 7%. The same applies to any program that mixes roles into a grammar repeatedly:
`Grammar but Role` per parse, slangs, actions stacking roles.

**Cost.** `LtmNfa::run` gains a parameter, and three node kinds a `PkgRef` instead of a `Symbol`
(about 15 match arms in `regex_ltm_nfa_run.rs`, `regex_ltm_nfa_guard.rs` and the builder). The
dependency list grows by the candidate contents: a few hundred bytes per NFA.

**Risk.** A question the build asks without recording it would let a sibling reuse an NFA that is
wrong for it. The recorded questions are the three the builder asks today; a new interpreter call
in the builder must record its answer. D4 catches an omission in every test that composes a
mixin. Replaying the questions costs about as much as one candidate resolution per inlined rule,
far less than a build.

## 4. Alternatives

- **Per-package token generations** (ADR-22695): rejected. The rebuilds it targeted were removed
  more simply, and it does not share anything between mixins.
- **ADR-17640 §2.4 as decided** (procedures keyed by package): shares between roots of one
  package, not between mixins. With D1 its fragments become package-relative too, so §2.4 can
  adopt this key when it is implemented.
- **Share by "the role overrides nothing the rule reaches"**: needs the override set of each role
  and the reach of each rule, which is the dependency list in another form, without a way to check
  it.

## 5. Plan

1. D1 (`PkgRef`, run package passed down) with no sharing: no behaviour change, measured flat.
2. D2 and D3 for site NFAs, with D4 and D5. Close-condition check on `det.raku`.
3. D3 for proto NFAs and the left-call verdicts.

Close condition (#22704): `det.raku` at least 10% below main before this ADR, identical output, and
the full Armenian bench median of 3 runs not above main's.

## 6. Outcome (2026-12-19)

Slices 1 and 2 landed: D1, then D2/D3 for site NFAs with the D4 debug check and the D5 switch.
Measured with callgrind on `det.raku`, same machine, main before this ADR against the branch:
2.108G -> 2.028G Ir (-3.8%), identical output, no D4 mismatch.

- Only 12 of the 36 site NFA builds were shared. The other 24 reach rules that each language's role
  overrides, so their NFAs really differ; sharing whole NFAs cannot remove them.
- Slice 3 was tried for the left-call verdicts (entries kept across a generation change while the
  resolutions they read return the same list). It made `det.raku` worse, 2.028G -> 2.052G: most
  queries are for new `(mixin, rule)` keys, which no kept entry answers, and collecting the deps
  costs more than the restamps save. The attempt is on branch `perf/22704-left-call-memo-tried`.
  Proto NFAs were not shared: their builds cost about 1.5% of `det.raku`.

The close condition (10%) is not met, and this ADR stops here. The remaining per-mixin cost is
resolving rules again for each new package (static token resolution inside NFA builds about 7%,
candidate resolution about 5%, the left-call graph about 8%); that needs a different design.
