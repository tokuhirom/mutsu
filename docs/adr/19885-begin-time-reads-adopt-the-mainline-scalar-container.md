# ADR-19885: BEGIN-time reads of a mainline scalar share the container its declaration fills

- **Status**: Accepted (approved by the maintainer, 2026-12-02; open questions decided below)

## Context

A value built at BEGIN time, or while declarations are registered before the
mainline runs, can hold an outer lexical's *container*. In rakudo the mainline
lexicals live in the unit's static lexpad: the compiler creates each container
while it parses, and the first (only) run of the mainline fills those same
containers. So a BEGIN-time capture of a mainline scalar sees every later run-time
assignment to it. mutsu creates the scalar's container when the run-time
declaration executes (`OpCode::SetVarDynamic` with `DeclReset::Fresh`), after
BEGIN-time code already copied a value out of the env mirror by name. The
capture holds `Any`, and later assignments go to a different container (#19885).

The issue was found through a routine trait argument
(`sub g() is probe(("x", $v)) { }`). Trait arguments run at registration, which
mutsu hoists to frame entry (`RegisterDecl`), so they hit the same gap.
#19882 made the env mirror carry a value assigned *inside* a BEGIN block. It did
not make the mirror and the run-time slot one container.

### Measurements (rakudo 2026.11, MoarVM, RakuAST frontend; mutsu main)

| Program | rakudo | mutsu |
|---|---|---|
| `my $u = 1; my @l = BEGIN { [\($u)] }; $u = 5; say @l[0][0]` | `5` | `(Any)` |
| `my $x = 1; my $r := BEGIN { $x }; $x = 9; say $r` | `9` | `(Any)` |
| `my $q; my $qq := BEGIN { $q }; $q = 7; say $qq` | `7` | `(Any)` |
| `my Int $t = 3; my $rt := BEGIN { $t }; $t = 8; say $rt` | `8` | `(Int)` |
| `my $v = 3; sub g() is probe(("x", $v)) { }; $v = 4` (trait keeps the list) | `("x", 4)` | `("x", Any)` |
| `my @a = 1; my $ra = BEGIN { @a }; @a.push(2); say $ra` | `[1 2]` | `[1 2]` |
| `my %h; my $rh = BEGIN { %h }; %h<k> = 1; say $rh` | `{k => 1}` | `{k => 1}` |
| `my $w = 5; BEGIN { $w = 10 }; say $w` | `5` | `5` |
| `sub f { my $y = 1; my $c = BEGIN { \($y) }; $y = 2; $c[0] }; f()` (every call) | `(Any)` | `(Any)` |
| the same in a `for` body (every iteration) | `(Any)` | `(Any)` |
| `package P { my $p = 1; our @l = BEGIN { [\($p)] }; $p = 3 }; say @P::l[0][0]` | `(Any)` | `3` |
| `class C { my $cv = 1; method get { BEGIN { \($cv) } } }; say C.get[0]` | `(Any)` | `1` |

So the gap is confined to **scalars declared in the unit mainline**:

- Arrays and hashes already share their container.
- A routine, closure or loop body gets fresh containers on every run, where rakudo
  agrees with mutsu.
- A package or class body does *not* share the compile-time container on rakudo.
  mutsu shares it there today, which is the opposite divergence (see Open questions).

## Decision

A BEGIN-time or registration-time read of a **mainline scalar whose declaration
has not run yet** yields a shared cell (`ContainerRef`), recorded on the
mainline frame's slot for that variable. When the mainline's declaration of that
scalar runs (`SetVarDynamic`, `DeclReset::Fresh`/`SeedIfUnbound`/`Shadow`), it
**adopts** the recorded cell: the initializer assigns into that cell, so the slot
and every BEGIN-time holder share one container. Each declaration adopts at most
once (the mainline runs once), and the record is then dropped.

- Scope: the compilation unit's mainline frame only, including an `EVAL`'d
  unit's mainline (rakudo: `EVAL q[my $u = 1; my $l := BEGIN { $u }; $u = 6; $l]`
  is `6`).
  Routine, closure, loop, package and class frames keep today's `Fresh` path
  unchanged.
- Adoption does not change the container's type constraint or default.
  `my Int $t` still type-checks its initializer, and a declared default still
  applies to `Nil`. The cell takes the declaration's constraint when it adopts
  (ADR-0042: the constraint belongs to the container).
- Cost: one check on the mainline declaration path ("is a pre-created cell
  recorded for this slot?"), as a per-slot flag or a small side table keyed by
  slot. It is `O(1)` and touches no other frame kind. Nothing changes for code
  without BEGIN-time captures.
- Where the cell is made: in the declaration-chunk read path (`run_decl_expr` /
  `eval_decl_trait_arg` and the BEGIN-block evaluation that reads outer lexicals
  by name). Today it copies the env mirror's value; instead it binds the name to
  a shared cell that the mirror also holds. This is the same capture shape
  closures already use (ADR-0025, ADR-0032), so no new container kind is needed.

## Consequences

- The BEGIN, trait-argument and `my $r := BEGIN { $x }` cases in the table match
  rakudo. It removes one source of "value captured at declaration time is stale"
  bugs in modules that build tables in traits or BEGIN blocks.
- The declaration path gains one more state ("adopt a pre-made cell") beside
  `Keep`/`SeedIfUnbound`/`Fresh`/`Shadow`. Its interaction with `Shadow`
  (`my $x = do { $x }` reads the new binding) and with a failed initializer
  (`Fresh` leaves `Any` for a CATCH to see) needs tests. An adopted cell must
  reset to `Any` on a failed initializer just as a fresh one would.
- GC: the pre-created cell is reachable from the BEGIN-time holder and from the
  side record until adoption. The record must be a GC root (or the cell an
  ordinary frame-slot value) so a cycle collection between BEGIN and the
  mainline's run does not free it.
- Precompiled modules: a module's mainline runs at load time. Its BEGIN-time
  captures are made when it compiles, in the precompiling process, so a cell
  recorded then does not survive into the loading process. The adoption record
  must be serialized with the compiled unit, or a precompiled unit's BEGIN
  captures stay by-value as today. This is the largest unknown; see Open
  questions.

## Alternatives considered

- **Re-evaluate trait arguments after the mainline's declarations run.** This
  would fix the trait case only. It also changes when trait code runs, which
  rakudo fixes at compile time. Rejected.
- **Pre-create every mainline scalar's container at compile time** (a full
  static lexpad). This matches rakudo most directly, but it changes every
  mainline declaration and the env-mirror/slot split (ADR-0039) for a gap that
  only BEGIN-time captures can observe. It is larger and riskier than adopting on
  demand. Kept as the fallback if on-demand adoption proves too intricate.
- **Leave it** and record a divergence. No roast file is known to depend on it,
  but it is a wrong answer in module code that builds data in traits, and the
  rule (`AGENTS.md`) is to match rakudo unless the maintainer decides otherwise.

## Decided questions

The maintainer decided both on 2026-12-02:

1. **Precompiled units**: out of scope for the first implementation. BEGIN captures
   in precompiled modules stay by-value for now. Serializing the adoption record is
   [#20021](https://github.com/tokuhirom/mutsu/issues/20021).
2. **Package and class bodies**: not changed here. Giving those bodies a `Fresh`
   container on their run, as rakudo does, is
   [#20022](https://github.com/tokuhirom/mutsu/issues/20022).
