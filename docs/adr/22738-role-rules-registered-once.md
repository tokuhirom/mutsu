# ADR-22738: A role's rules are registered once, under the role that declares them

- **Status**: Accepted (tokuhirom, 2026-12-19); stopped at stage 1 by D8's stop rule (§6)
- Date: 2026-12-19
- Issue: [#22738](https://github.com/tokuhirom/mutsu/issues/22738), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's Armenian benchmark).
  Fixes [#22773](https://github.com/tokuhirom/mutsu/issues/22773) (a role's own token loses to
  the token of a role it does) on the way.
- Follows: [ADR-22723](22723-grammar-mixins-delegate-rule-analysis-to-their-base.md) (stopped at
  -7.6%: each language role's scope holds copies of the base role's rules, §6),
  [ADR-22704](22704-share-ltm-nfas-between-sibling-mixins.md) (stopped at -3.8% for the same
  reason).
- Related: [ADR-0019](0019-compiled-declarations-and-unified-method-dispatch.md) D8 (role bodies run from precompiled
  ops at composition), [ADR-0046](0046-proto-token-ltm-shares-one-ranking-mechanism.md) (proto ranking and its
  declaration-order tie-break).

## Decision question

Composing a role that does another role runs the parent role's body again, with the composer as
the owner of its rules, so every composer gets its own copy of every inherited rule. Should an
inherited rule instead be registered once, under the role that declares it, and found by every
composer through its composition?

## 1. Context

### 1.1 What happens today

`run_role_body_for_composition` (src/runtime/registration_class_augment.rs) runs a role body's
deferred ops for each composition. A `token`/`rule`/`regex` op is registered under the
*composer* (`regex_owner`), not the role: the body is run as if the rule were a method copied
into the composing type. When role `Lang does Base` is composed into a grammar or mixed into one
(`G but Lang`), `Base`'s body runs too, with the same composer, so `Base`'s rules are registered
again under that composer.

Lingua::NumericWordForms has 18 language roles, each `does Roles::WordedNumberSpec`, a role of
135 rules. Each language is mixed into the base parser (`WordFormParser but Roles::<Lang>`), so
each composition registers the language's ~40 rules plus the 135 copies, ~240 registrations in
all. None of the 135 bodies reads `$?ROLE`, `::?CLASS`, `$?PACKAGE`, a role parameter or a
role-body lexical: every copy is the same rule.

### 1.2 What the copies cost

Measured on a build with #22765 and #22771 (callgrind, warm). `det.raku` parses one Armenian
number and composes each of 17 other languages, in a fixed order (1.607G Ir). Splitting it:
loading the module costs 391M, and composing the 17 languages (each with a failing parse) costs
486M, about 28.6M per language. Of that per-composition cost, the parts that scale with the
number of rules the composer holds:

| part | 17 compositions | share from the 135 copies (est.) |
|---|---|---|
| running the role bodies (`TokenRule` ops fall back to `run_block_raw`) | 149M | ~80M |
| registering the rules (`insert_token_def_in`) | 37M | ~21M |
| the left-call graph over the composer's rules | 57M | ~40M |
| site and proto NFA builds | 130M | ~40M |
| parsing rule bodies | 21M | ~12M |
| the rule `:my $*x` table, rebuilt by scanning every token key per generation | 46M | ~25M |

That is about 220M of `det.raku` (-13%). The full proxy (`fixed.raku`, 2.274G) composes the same
languages, so the same ~200M is about -9% there. The NFA and left-call shares depend on how much
ADR-22723's delegation and ADR-22704's sharing can then reach, since a language's own scope would
hold only its own ~40 rules.

### 1.3 A wrong answer in the same place (#22773)

```raku
role Base { token TOP { <x> }; token x { 'b' } }
role Lang does Base { token x { 'l' } }
grammar G2 does Lang {}
say so G2.parse('l');   # rakudo: True, mutsu: False
```

`Base`'s body runs after `Lang`'s, both register `x` under `G2`, and the later registration wins.
In rakudo the nearer role's `x` wins (its methods are composed first, and a role's method is not
replaced by one from a role it does). Lingua's `sym<Armenian>` against `sym<General>` tie-break
works today only because `insert_token_def_in` keeps the first registration's stamp.

### 1.4 What rakudo does

A role's methods, rules included, are code objects of the role. Composition adds them to the
composer's method table; it does not run the role body again per rule. `::?CLASS` in a role is a
type parameter bound at specialization, and a parametric role is specialized once per argument
list, not per composer.

## 2. Decision

### D1. Which rules are shared

A rule declared in a role body is **shared** when its registration does not depend on the
composer:

- the role is not parametric (no type parameters, no `[$x]` value parameters);
- the rule's body and signature name none of `$?ROLE`, `::?ROLE`, `$?CLASS`, `::?CLASS`,
  `$?PACKAGE`, `::?PACKAGE`, `&?ROUTINE`, a variable declared in the role body, or a qq thunk
  (`"…"` atom) whose code reads one;
- it is not declared inside a nested block of the body (`if`, `do`, a phaser) whose run decides
  whether it exists.

The check is static, over the rule's AST, once per role declaration. Every other rule is copied
per composition as today. Lingua's 135 base rules are all shared.

### D2. Registration

A shared rule is registered once, under the declaring role's own package, the first time the
role's body runs (its declaration, or its first composition). A composition records, per
composer, the ordered list of roles it composed (`composed_rule_roles`: the composer's own roles
first, each followed by the roles it does, depth-first, without duplicates, the order rakudo
composes methods in). A composition that finds a role's shared rules already registered runs
only the role's non-rule ops and its copied rules.

### D3. Resolution

`resolve_unqualified_token_defs_in_pkg` looks a name up in, in order:

1. the composer's own scope (rules it declares, and copied rules);
2. each role of `composed_rule_roles(composer)`, in its order;
3. the composer's MRO, as today, applying 1 and 2 to each class in it.

The first scope that has the name answers it. Proto variants (`name:sym<…>`) are collected over
every scope of steps 1 and 2 at the same level, since a role adds candidates to the composer's
proto rather than hiding it. A shared rule runs with the composer as its dispatch package
(`<.ws>` and other calls inside it resolve from the composer, as a copy's do today). Its
declaration package stays the role. This order makes a role's own `x` win over the `x` of a role
it does, which fixes #22773.

### D4. Declaration order

The LTM tie-break between proto candidates of equal length is declaration order (ADR-0046).
Candidates from different scopes of D3 are ordered by scope, nearest first, and by their own
stamp within a scope. This is the order rakudo's composition gives, and it keeps Lingua's
`sym<Armenian>` ahead of `sym<General>` without the first-stamp rule of `insert_token_def_in`.

### D5. Caches and invalidation

Composing a role into a new composer adds one list to `composed_rule_roles` and bumps
`TOKEN_DEFS_GEN`, as registering the copies does today. Every cache keyed by (rule, package)
keeps working, because resolution is still asked per package. The caches that index rules by
their declaring scope (the left-call graph, `PARSED_TOKEN_CANDIDATES`, the site and proto NFAs,
ADR-22723's raw lists) now find the 135 base rules in one scope, the base role's, so the
analyses ADR-22704 and ADR-22723 share across mixins reach them.

### D6. Introspection

`.^methods`, `.^find_method`, `.^lookup` and `.can` list and find a composer's rules from D3's
resolution, not from the registry keys. They answer the same names they answer today. A shared
rule's method object reports the role as its package (`.package`), as rakudo's does.

### D7. Switch and checks

- `MUTSU_ROLE_RULE_SHARE=off` copies every rule as today. It is part of the compile-inputs
  environment fingerprint, because a precompiled module's role table differs.
- Debug builds resolve every shared lookup a second time the old way, against copies registered
  in a shadow table, and assert the same candidates in the same order.
- `t/` gains role-composition cases for D1's exclusions (role parameter, `$?ROLE`, `::?CLASS`,
  role-body lexical, conditional declaration) and for D3/D4's order, each checked against
  rakudo first.

### D8. Stages and stop rule

1. D1-D5 with D7, measured on `det.raku` and `fixed.raku`. Stop if `det.raku` improves by less
   than 8%: the change is reverted and this ADR records the measurement.
2. D6.

## 3. Gain and cost

| | |
|---|---|
| Gain | `det.raku` about -13%, `fixed.raku` about -9% (§1.2); fixes #22773; a module's rules exist once, so the analyses of ADR-22704/22723 apply to role-composed grammars |
| Size | ~700-1,000 lines: the eligibility check, the composition list, resolution, ordering, introspection, the debug shadow table |
| Risk | Medium. Resolution order changes for every grammar composed from roles; a rule wrongly judged composer-independent would read the wrong `$?ROLE`/lexical; introspection results are rebuilt from resolution. D1 is conservative, D7's shadow check covers the order, and roast S14-roles/S05-grammar plus Lingua and the other grammar-heavy dists in the ecosystem ledger check the rest. |

This does not reach rakupp on its own: Armenian is 0.625 s against rakupp's 0.368 s, and this is
about -9% of instructions. The rest of the gap is the grammar actions (ADR-22739) and the
remaining per-composition work (module role bodies that are not rules).

## 4. Alternatives considered

- **Keep copying, memoize each analysis by rule body.** ADR-22704 and ADR-22723 did this per
  analysis and stopped at -3.8% and -7.6%: each analysis needs its own content key, and the
  registration and body runs stay.
- **Make the language roles not `does` the base role in the module.** That is changing the module,
  which mutsu does not do ([ADR-0096](0096-batteries-adoption-policy.md)).
- **Share every rule, including those that read `$?ROLE` and role lexicals, by binding them per
  composer at call time.** That is rakudo's model in full. It needs a per-composer environment
  for each shared rule's closures, and the conservative D1 already covers the benchmark's rules.

## 5. Open questions

- Whether `augment` of a role after composition (rare) must update every composer's view; today
  it re-runs nothing for existing composers either.
- Whether D1's exclusion of conditionally declared rules matters for any ecosystem dist.

## 6. Stage 1 measured, and stopped (2026-12-19)

D1-D3 with D6 were implemented (branch `perf/22738-role-rules-shared`, commit `43386d1f51`, not
merged): a parent role's composer-independent rules registered once under the role, each composer
recording the roles it reaches, and the rule walks expanding a scope list with those roles.
Callgrind, warm, against the same main:

| | before | after | change |
|---|---|---|---|
| `det.raku` | 1.610G | 1.520G | -5.5% |
| `fixed.raku` | 2.275G | 2.229G | -2.0% |
| rule registrations (`det.raku`) | 5,219 | 2,384 | |
| role body runs (incl.) | 155M | 113M | |
| `:my $*x` table rebuild | 46M | 21M | |
| left-call graph (`left_cone_is_acyclic`) | 18M | 18M | |
| NFA builds (`NfaBuilder::build`) | 101M | 103M | |

`det.raku` fell short of the -8% stop rule, so stage 1 is not merged. The registrations and
role body runs went as §1.2 expected, but the left-call graph and the NFA builds did not move.
(§1.2's 57M for the left-call graph counted callgrind's recursive cycles; measured from outside
the cycle it is 18M.) Both are keyed by the dispatch package (and the token
generation), not by the declaring scope: a mixin's walk still analyses every reachable base rule
again, in the mixin's package, because a callee may resolve differently there (a language role
overrides rules the base rules call). Holding those analyses per declaring role would need their
results to be independent of the callee resolution, which they are not; a per-pattern memo keyed
by the callees' answers was tried for the left-call graph under ADR-22704 and was slower.

#22773 is fixed separately, without sharing: a parent role's plain rule is not registered over a
rule the composer already holds (`src/runtime/role_ancestor_rules.rs`), which keeps the nearer
role's rule as rakudo does.

