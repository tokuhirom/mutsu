# ADR-19807: Classify the operator once per position, and climb precedence over it

- **Status**: Proposed

## Decision requested

Should the expression parser stop letting each precedence level probe the source
text for its own operators, and instead:

- read the operator at a position **once**, into a classified token (operator,
  precedence, associativity, kind);
- then run **one** precedence-climbing loop over those tokens?

**Pros**

- Removes the largest remaining share of parse cost: about a quarter to two fifths
  of it, see *Expected effect*.
- One place decides what operator stands at a position, instead of seventeen levels
  that each re-derive it.
- User-defined operators, `is tighter`/`is looser`/`is equiv` and slang-added infixes
  become data in one table, not special cases scattered over levels.

**Cons**

- A large parser refactor: the expression levels in `src/parser/expr/` are rewritten.
- Error messages are produced by the levels today. They must come out byte-identical,
  so the refactor has to reproduce the expected-token lists exactly; see *Risks*.
- The permissive custom-infix rules (`parse_custom_infix_word`) and several
  context-sensitive operators need careful porting.

**Question for the maintainer:** accept this direction and let it proceed in the
staged migration below, or keep the per-level structure and stop #19807 at its
current ~1,000 Ir per source byte?

## Context

#19807 asks for parsing at ≤ 400 instructions per source byte. Steps (a) and (b) and
the following slices brought `bench-threads-serial` from ~1,200 to ~1,000 Ir/byte:

- #19833, #19842, #19846, #19849: parse errors that allocate nothing, whitespace in one
  byte pass, static single-character descriptions;
- #19853: ASCII identifiers skip NFC;
- the statement dispatch on the leading word, which needs no ADR.

What remains is not re-parsing. `statement` runs about once per statement, and the
statement memo works. The remainder is **per-position probing**. `expression()`
descends through seventeen levels for every operand, from `ternary` down to
`primary`; `docs/parser-overview.md` lists them. Each level:

1. calls the next level for its left operand;
2. skips whitespace (`ws`);
3. probes the text for its own operator set, failing with a `PError` when none is
   there.

So an operand followed by `;` is probed for an operator about fifteen times, once per
level, and fails at every one of them. On `bench-threads-serial` (66 lines):

| probe | calls |
|---|---:|
| `parse_custom_infix_word` | 479 |
| meta-bracket operators | ~290 |
| compound-assign operators | ~98 |
| the per-operator `LexicalScope` walk for user-declared infix symbols | ~700 |

Each probe is cheap. Their number is the cost, and no single function is above ~6% of
the parse any more.

## Decision (proposed)

1. **An operator token classifier.**
   - Input: a position, the grammar's operator tables (built-in plus user-declared,
     with their precedence traits) and the lexical context the current levels
     consult (e.g. whether a `<` can start a subscript).
   - Output: `Option<OpToken>` carrying the spelling, the precedence level (the
     existing `PREC_*` values), associativity, kind (infix, list-infix, chaining,
     ternary, meta-op) and the bytes consumed.
   - Matching follows longest-token: a declared `+-` beats the built-in `+`, as the
     current levels already do pairwise.
2. **One precedence-climbing loop** replaces the per-level functions above
   `prefix_expr`:
   - parse a term;
   - classify the operator once;
   - compare its precedence with the loop's minimum;
   - recurse for the right operand at the operator's precedence, plus one for
     left-associative operators;
   - handle chaining, list associativity and the ternary in the loop.

   `prefix_expr`, `postfix_expr` and `primary` stay as they are.
3. **Errors are reproduced, not redesigned.** When the loop cannot continue, the
   expected-token list is built from the classifier's table, in the order the
   current levels would have offered their descriptions. Every rendered message
   stays byte-identical. The roast and `t/` error-message tests are the oracle, plus
   a differential test that runs both parsers on a corpus during the migration.

## Expected effect

From the call profile of `bench-threads-serial` after the leading-word dispatch:

- the level descent (frames, `ws` per level, probes and their `PError`s) is roughly
  25–40% of the parse;
- the classifier costs about one probe sequence per operator position instead of one
  per level.

Estimate: ~1,000 → ~600–750 Ir per source byte. This alone does not reach 400; the rest
is in term parsing (`primary_term` and the postfix loop) and statement-level bookkeeping.
That is follow-up work this ADR does not decide. The estimate will be re-measured on
the prototype of stage 1 before stage 2 proceeds.

## Risks

- **Error messages.** The highest risk. Today's messages come from the order in which
  levels fail and from `BestError`'s tie merging. The new loop must rebuild the same
  ordered expected-lists. Mitigations:
  - a differential test over a corpus of failing inputs (every `t/` and roast
    error-message case), parsing with both implementations during the migration;
  - the gate's error-message suites.
- **User-defined operators.** Several behaviours must hold:
  - a trait-less `sub infix:<...>` binds at additive precedence;
  - `is tighter`, `is looser` and `is equiv` resolve relative to an existing operator;
  - undeclared speculative words keep the loose last-resort level, or `42 but Str` would
    parse as `infix:<but>`;
  - a circumfix closing delimiter is never an infix.

  All of these become rows of the classifier's table. The existing `t/` coverage
  of them (operator, precedence-trait and slang tests) must pass unchanged.
- **Slangs.** A slang that adds infixes or statement controls hooks the parser today
  (ADR-15762's `statement-control` hook, the L10N vocabulary for keywords and infix
  words). The classifier must consult the same hooks. An `L10N` infix spelling, for
  example, is a classifier row in the active vocabulary. A slang that *replaces*
  expression parsing wholesale keeps its existing entry points.
- **Context-sensitive tokens.** These currently depend on which level asks:
  - `<` as an operator versus the start of a `<...>` subscript or word list;
  - `..` versus `...`;
  - `x`/`xx` after a term versus as an identifier;
  - `=` inside a declaration;
  - `:` adverbs.

  The classifier takes the same context flags the levels pass today; the cases are
  enumerated in stage 1.

## Migration plan

1. **Classifier only.**
   - Add `OpToken` and the classifier, with the built-in and user-declared tables.
   - Use it as a fast negative check in the existing levels: "is any operator of
     this level here?". A level whose operators cannot be at the position skips its
     probes.
   - No structural change and no error-path change. Measure.
2. **Precedence-climbing loop** behind the differential test.
   - Run old and new on the corpus and fail on any AST or error-message difference.
   - Switch to the new loop when the corpus is clean, and keep the old levels one
     release for comparison.
3. **Remove the old levels** and the differential scaffolding.

Each stage is its own PR, measured on parse Ir/byte and the whole-process bench rows,
with the error-message suites in the gate.

## How rakudo does it (reference)

Rakudo's grammar inherits `EXPR` from NQP's `HLL::Grammar`. It is an operator-precedence
parser over a term/operator stream:

- `termish` parses a term with its prefixes and postfixes;
- `infixish` matches the next infix through the `infix` protoregex, whose candidates
  are chosen by **longest-token matching** across all of them, user-added ones
  included;
- each operator carries an `O(...)` precedence record (`prec`, `assoc`, `dba`), and
  `EXPR` shifts or reduces on an operator stack by comparing `prec` strings.

So rakudo identifies the operator at a position **once**, by LTM over every candidate,
and precedence is data on the matched token. That is the shape this ADR proposes.

User-defined operators enter by deriving a new grammar with the extra protoregex
candidate, mixed into `%*LANG`. `is tighter`/`is looser`/`is equiv` compute the new
operator's `prec` string from an existing one. Slangs mix into `%*LANG` the same way.

How rakupp does it was not checked for this ADR.

## Alternatives considered

- **Keep the levels and add per-level negative checks only** (stage 1 alone). Cheaper,
  lower risk, and likely a fraction of the gain. Stage 1 is exactly this, so it can be
  the stopping point if stage 2 is declined.
- **A separate lexer for the whole source.** Rejected: Raku's lexing is
  context-dependent (quoting constructs, slangs, heredocs), and mutsu's parser is
  scannerless by design.
- **Memoize operator probes per position.** The per-statement memo already exists, and
  per-position memo bookkeeping would cost about as much as the probes it saves.
