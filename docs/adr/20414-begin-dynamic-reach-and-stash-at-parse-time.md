# ADR-20414: What a BEGIN with dynamic reach or a stash effect does once the prologue goes

- **Status**: Accepted as A2 + B1 (maintainer decision, 2026-12-08, [comment on #20415](https://github.com/tokuhirom/mutsu/pull/20415#issuecomment-7503612484)); A3 is not taken.
  **Implementation deferred** (2026-12-22): such a BEGIN already prints the same output as rakudo,
  so the move off the prologue would change nothing a user sees; #20414 is closed as low impact
  and recorded in [low-impact-closed.md](../low-impact-closed.md). The decision stands for
  whenever a program shows a difference.
- **Issue**: [#20414](https://github.com/tokuhirom/mutsu/issues/20414)
- **Relates to**: ADR-20166 (§2.4, close condition), ADR-17558 (§7.1, §7.20, divergence C18),
  ADR-19959 (packages compose at parse time), ADR-0134 (the BEGIN-time prologue)

## 1. Context

ADR-20166 closes when no top-level `BEGIN` of `t/` or the whitelisted roast is left in the
BEGIN-time prologue. §7.1's transitional rule, §7.20 and divergence C18 are deleted at that point.
§7.1 is the rule that makes one kept `BEGIN` hold every later compile-time effect in the prologue.

On 2026-12-05, 74 BEGINs in 44 files were still kept. Only three whitelisted roast files keep one:

- `S10-packages/precompilation.t` declares a dynamic variable;
- `S11-modules/require.t` runs `EVAL` that reaches names dynamically;
- `S01-perl-5-integration/exception_handling.t` runs `EVAL :lang<Perl5>`.

What blocks the rest falls into two groups that ADR-20166 left open:

- **A. Dynamic reach.** The body compiles or loads code the closedness scan cannot read:
  - an `EVAL` of source text, after the unit has declared something;
  - `EVAL :lang<...>`;
  - `require`;
  - `CALLER::`/`MY::` symbolic lookups;
  - a `use lib` whose argument the parse does not fold.
- **B. ADR-20166 §2.4.** The `BEGIN` reaches something the unit pad does not model:
  - an `our` variable;
  - a package-scoped routine;
  - a stash write (`GLOBAL::<$y> = 1`);
  - the unit's own dynamic variable (`my $*d`).

What rakudo prints, next to mutsu today, where the `BEGIN` runs in the prologue:

| Program | rakudo | mutsu |
| --- | --- | --- |
| `my $x = 5; BEGIN { say EVAL q[$x] }` | `(Any)` | `(Any)` |
| `sub f { 7 }; BEGIN { say EVAL q[f()] }` | `7` | `7` |
| `my $x = 5; BEGIN { $x = 3; say EVAL q[$x] }; say $x` | `3`, `5` | `3`, `5` |
| `BEGIN { say (try require Zzz::Nope) // "nope" }` | `nope` | `nope` |
| `our $x = 5; BEGIN say $x.raku` | `Any` | `Any` |
| `our $x = 5; BEGIN { $x = 9 }; say $x` | `5` | `5` |
| `BEGIN { GLOBAL::<$y> = 1 }; our $y; say $y` | `1` | `(Any)` (wrong) |
| `package P { our sub ps { 3 } }; BEGIN say P::ps()` | `3` | `3` |
| `my $*d = 5; BEGIN say $*d.raku` | `Any` | `Any` |

So the prologue already gives rakudo's answer for each shape except the stash write. What it gets
wrong is the **order**: the `BEGIN` runs after every `use` of the unit, and under §7.1 everything
after it runs late too. That is the gap C18 records.

## 2. Options

### A. Dynamic reach

- **A1. Keep the prologue for it, with §7.1.** Nothing changes. ADR-20166 cannot close, and §7.20
  and C18 stay.
- **A2. Run it at parse time against the unit pad.** This is rakudo's model: its `EVAL` at BEGIN
  time compiles against the compile-time lexical scope as far as the parse has reached.
  - An `EVAL` compiles its text with the unit pad (ADR-20166 §2.1) as its outer scope. The names
    the unit has declared so far resolve to the pad's containers and routines. A later name is
    undeclared, as on rakudo.
  - `require` loads at parse time through the compile-time loader, which already loads a `use`.
  - `EVAL :lang<Perl5>` and other foreign languages run the same way, since their text never
    names a unit lexical.
  - A non-folded `use lib` argument is evaluated as a parse-time `BEGIN` would be, and the result
    is applied to the parse's search path (ADR-20166 §2.3).
- **A3. Keep a prologue for it, without §7.1.** Such a `BEGIN` still runs in the prologue, but
  holds nothing back: later effects run at parse time. The order between the two is then
  mutsu's own, not rakudo's, and each shape becomes a recorded divergence.

### B. `our`, package routines, stash writes and dynamic variables (§2.4)

- **B1. Extend the unit pad to the stash.** When the parser finishes an `our $x`, the package's
  stash entry is created in its static state. A parse-time `BEGIN` binds it, and the unit's
  declaration adopts it, as ADR-20166 §2.2 does for `my` variables.
  - An `our sub` is installed when its package composes at parse time (ADR-19959).
  - A stash write then lands in the same container the unit later reads, which fixes the
    `GLOBAL::<$y>` row.
  - A `my $*d` gets a pad entry that a parse-time frame exposes to dynamic lookup.
- **B2. Keep §2.4 in the prologue (A1 or A3 for these shapes).** This keeps today's answers and
  the `GLOBAL::<$y>` bug.

## 3. Recommendation

**A2 and B1, with A3 as the documented fallback for any shape not yet modelled.** (Decision: A2 + B1 were accepted; A3 is not taken, so every shape is modelled and the prologue is removed.) §7.1, §7.20
and C18 can then be deleted as ADR-20166 intended. A shape that still needs the prologue keeps
it without holding back later effects. It is listed in `docs/rakudo-divergences.md` until it is
modelled.

- A2 is rakudo's order and needs no new mechanism beyond what the pad already provides: an
  `EVAL`'s outer scope and the loader's parse-time load.
- B1 extends the pad that ADR-20166 introduced and the adoption that ADR-19959 uses for packages.
  It also fixes a wrong answer today (`GLOBAL::<$y>`).
- A1 and B2 leave ADR-20166 permanently open.

## 4. Consequences

- An `EVAL` at parse time can run arbitrary code during the program's parse. That is already true
  of every parse-time `BEGIN`. It stays confined to the program's parse in the running interpreter
  (ADR-17558 §2.5): analysis paths (`--dump-*`, `src/analysis/`, the LSP) still never execute.
- `require` at parse time loads a module earlier than today, in rakudo's order. A module with load
  side effects (printing, writing files) now runs them before later `use`s, as on rakudo.
- The divergence list gains an entry per A3 shape until it is modelled, and loses C18.

## 5. Open questions

- Does an `EVAL` at parse time see the unit's routines declared *after* the `BEGIN` (rakudo: no)?
  A2 says no. That needs a check that the pad holds only finished declarations, which ADR-20166
  §3 already requires.
- Is a parse-time frame for dynamic lookup (B1, `my $*d`) worth its cost, or should the unit's
  dynamic variables stay an A3 shape?
