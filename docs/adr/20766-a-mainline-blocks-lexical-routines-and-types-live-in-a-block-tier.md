# ADR-20766: A mainline block's lexical routines and types live in a block tier, which a unit-level routine never sees

- **Status**: Accepted (2026-12-13, by tokuhirom)
- Related: ADR-12529 (frames resolve names through the static link; amendment
  A1), ADR-0113 (frame-lexical routines), #20766 (the carrier), #12529 (the
  campaign it is a slice of).

## 1. Context

A routine declared at a compilation unit's top level resolves its free
routine and type names in the unit's scope. mutsu resolves them in whatever
block the mainline is executing when it is called:

```raku
sub h {"top"}; sub f { h() }; { my sub h {"inner"}; say f() }        # rakudo top, mutsu inner
class K { method m {"top"} }; sub g { K.m }; { my class K { method m {"inner"} }; say g() }   # same
sub h2 {"top"}; sub f2 { h2() }; if True { my sub h2 {"inner"}; say f2() }   # same in if/for bodies
```

A `my $v` does not leak: a variable has a slot, and the routine's free `$v`
is read through its capture. Routines and types do not have slots in the
mainline:

- **Routines.** Both declarations above are registered in the flat routine
  registry under the same key `GLOBAL::h` (`--dump-bytecode` shows two
  `sub GLOBAL::h/0#…`). The block's registration replaces the unit's for the
  block's lifetime (`DoBlockExpr`'s `scope_routines` snapshot and restore,
  `BlockScope` likewise), and `f`'s `CallFunc h` resolves through the registry.
- **Types.** A statement-position block at the unit level opens no env tier
  of its own (`DoBlockExpr` with `isolation: None`), so `my class K` binds into
  the mainline tier. `f` is a frame root whose static link is `UnitOuter`;
  `Env::program_scope_from` answers the live mainline tier, which holds the
  block's `K`.

Inside a routine the same shapes already answer `top`: a `my sub` declared in
a routine body is a frame lexical (ADR-0113) or a routine-local registration
dropped on return, and a callee's program scope is below the caller's frame.
Only the unit's mainline mixes "the scope a unit-level routine was declared
in" with "a block the mainline happens to be inside".

## 2. Decision

**A mainline block that declares a lexical routine or a lexical type opens a
block tier, and its lexical routines and types live there, not in the unit's
registry entry or tier.**

1. **The compiler marks the block.** A block of the unit's mainline (a bare
   block, an `if`/`elsif`/`else`/`with`/`given` body, a loop body) whose own
   statements declare a *lexically scoped* routine or type is compiled with a
   block tier. Every other block is compiled as today. This is the whole cost
   decision: the tier exists only where a declaration needs it, which is rare
   in hot code and never in the benchmark bodies.

   Which declarations are lexical follows each declarator's default scope, as
   in rakudo (checked on 2026.11):

   | Declaration in the block | Default scope | Opens the tier |
   | --- | --- | --- |
   | `sub h`, `multi h`, `my sub h`, `my multi h`, `proto h` | `my` | yes |
   | `my class K`, `my role R`, `my grammar G` | `my` | yes |
   | `my enum E`, `my subset S`, `my constant C` | `my` | yes |
   | `class K`, `role R`, `grammar G`, `module M` | `our` | no |
   | `enum E`, `subset S`, `constant C` | `our` | no |
   | `our sub h`, `our class K` | `our` | no |

   A bare `class`/`enum`/`subset`/`constant` in a block is installed in the
   enclosing package and is visible to a unit-level routine in rakudo too
   (`{ class C {} }; ::("C")` finds it), so it stays where it is today. A bare
   `sub` or `multi` is lexical, which is the routine half of #20766.

   **Out of scope: a `my` operator** (`my sub infix:<+>`). Operator candidates
   are found through the lexical operator table and the compile-time
   `LexImport*` prefixes (ADR-8751), not through a by-name call or the
   program scope, so the tier does not change how they resolve. Whether a
   unit-level routine sees a block's `my` operator is filed as its own issue
   when this ADR is implemented.

2. **The block tier holds the declarations.** Entering the block pushes an
   env tier flagged `mainline_block`; its `my sub h` binds `&h`, and its
   `my class K` binds `K`, in that tier. Neither is registered under the
   unit's registry key. Leaving the block pops the tier; there is nothing to
   restore, so the block drops its routine-registry snapshot.

3. **The block's own code resolves them lexically.** The compiler knows that
   a bare `h()` or `K` inside the block names the block's declaration, and
   emits the call through the chunk's lexical routine table (ADR-0113's
   `lexical_routines`, extended from a routine body to a block range) and the
   type through the block tier. A routine or closure declared inside the block
   reaches them through its capture of the block, as it reaches the block's
   variables.

4. **A unit-level frame never sees a block tier.** `program_scope_from` skips
   the tiers flagged `mainline_block` above the unit's own tier. A routine
   declared at the unit's top level (`outer_is_unit`) therefore resolves
   `h` and `K` in the unit tier and the registry, which hold only the unit's
   declarations.

   **A routine declared inside a tier-opening block always captures the
   block's activation.** ADR-12529 A1 builds that capture (the static-view
   table, `capture_lexsub_activation`) only under its unit latch. In a block
   that opens a tier it is built unconditionally, latch or not: the frame of
   such a routine links capture-first, with the capture's fallback at the
   block tier, so it sees the block's `&h` and `K` whether it is called from
   inside the block or escaped (`&r` returned and called later). This is A1's
   alternative A, restricted to the blocks this ADR's step 1 selects; every
   other block-declared routine keeps today's behaviour. A1 §9.3's
   acceptance condition carries over: the implementation measures Red's whole
   suite (it latches through `CALLERS::OUTERS::` and runs `EVAL` heavily)
   against the merge base, release builds, and the change lands only with
   pass/fail identical on every file and wall time within noise.

5. **Reflection follows the tier.** `MY::`, `CALLER::LEXICAL::`, `EVAL` in
   the block and `&h` as a value find `&h` in the block tier, as they find a
   variable. `&OUTER::h` from inside the block names the unit's `h`.

## 3. Consequences

- The three shapes of §1 answer `top`, as in rakudo, and the block's own calls
  still answer `inner`.
- A block's lexical routine no longer exists in the registry, so `state`
  variables and wraps of it (`&h.wrap` inside the block) are carried by the
  code object in the block tier. ADR-0113 already does this for a routine
  body's frame lexicals, and its rules (`state`/`once` disqualify the frame
  lexical form) apply here: such a routine keeps a per-activation code object
  built at the block's entry.
- `program_scope_from` gains a flag test per tier walked; its order is
  unchanged.
- The routine registry stops being written on entry to such a block, so
  `fn_resolve_gen` no longer moves twice per execution of the block.

## 4. Verification

- A `t/` file checked against rakudo: the three shapes of §1 (with `my sub`,
  bare `sub` and bare `multi`); a bare `class` in the block, which stays
  visible to a unit-level routine as in rakudo; the block
  calling its own `h`; a routine declared in the block calling `h`, called
  from inside and (escaped as `&r`) from outside the block; a `my class` used
  as a type constraint inside the block and from a unit-level routine;
  `state` in the block's routine across two runs of the block; `&h.wrap`
  inside the block; `EVAL 'h()'` inside the block.
- The full `t/`, the roast whitelist (`S02-names`, `S04-declarations`,
  `S06-routines`, `S12-class`), and the Cro and Red batteries, which declare
  `my sub` in `supply`/block bodies.
- Red's whole suite against the merge base (step 4's condition, inherited from
  ADR-12529 A1 §9.3).
- A callgrind A/B on a loop whose body declares no routine (must not move) and
  one that does (the tier push against today's registry snapshot).

## 5. Alternatives rejected

- **A block tier for every mainline block.** Correct, but every hot loop
  body at the unit level pays a tier push per iteration for nothing; the
  compiler knows statically which blocks need one.
- **Static link only for the unit-level routine's free names** (resolve
  `f`'s `h` at compile time to the unit's declaration). It fixes routines but
  not types bound in the mainline tier, and a by-name rebinding of the unit's
  `&h` (`&h.wrap`, `EVAL`) would have to poison it, the incomplete-analysis
  shape.
- **Find the right declaration at the call, through the dynamic chain.** The
  dynamic chain is not the static chain (ADR-12529 §1): a routine called from
  inside the block must not see the block, one declared inside it must, and
  only the static link tells them apart.
- **Leave it to ADR-12529 phase 3's removal of the registry as a routine's
  binding.** That is the end state this ADR moves toward, but it changes every
  routine; this decision is bounded to the blocks that declare something.

## 6. Open questions

- Settled in the text above: the capture is unconditional in a tier-opening
  block (§2 step 4), and `my` operators are out of scope (§2 step 1).
- Whether `our`-scoped declarations in a block (`class K` inside `{ }`) need
  anything: they are package members visible to every routine in rakudo, so
  this ADR leaves them as they are.

## 7. Implementation

1. **Closed routines (§2 step 3).** A mainline block's own routine that is
   *closed* needs no capture of the block, so it needs no tier either: the
   compiler (`src/compiler/block_lexical_routines.rs`) makes it a frame
   lexical of the block, as ADR-0113 does in a routine body. It registers
   nothing; the block's call sites, and those of closures and routines
   declared in the block, dispatch through the chunk's lexical routine table.
   Because the unit shares one chunk across its blocks, the table is keyed
   by constant index (`CompiledCode::block_lexical_routines`): each block's
   calls get a constant of their own, so two blocks declaring the same `h`,
   and the unit's own `h`, never meet. A routine is closed when its body
   names no free variable, holds no `state`/`once`/cached/flip-flop state, is
   not a `multi`, has one declaration in the block, and the block neither
   reads `&h` nor runs `EVAL`. Every other block routine keeps the registry
   form until step 2 lands, and so do types.
2. **Types hidden by name (§2 step 4's first half).** A mainline block
   already runs in an env tier of its own (`OpCode::BlockScope`'s
   `open_block_env_tier`), but that tier also carries the block's by-name
   writes to outer variables, so a unit-level frame cannot skip it whole.
   Instead the unit's existing hide set (`CompiledCode::unit_hidden_lexicals`,
   #13604/#17630) gains the block's `my class`/`my role` spellings and their
   type-only keys, also where the unit itself declares a package type of the
   same spelling: the unit-level routine's lookup stops at its frame root and
   the bareword falls through to the package type.
   `Env::get_lexical_type_binding` honours the hide set. A unit-level
   `my class K` shadowed by a block's `my class K` is not covered (hiding
   would lose the unit's own lexical binding), nor is a role a unit-level
   routine composes by name into a class it declares (`class :: does R`).
   The type identity check let a block's `K` instance pass as the unit's
   `K` through the demangled spelling; #21834 limits that bridge to a
   spelling that names no other registered type.
3. **Routines that are not closed: the unit's view (#21848).** A block
   routine that is not closed keeps the registry form, so a unit-level
   routine called from the block used to resolve its callee to the block's
   same-named routine. Instead of a tier, the registration records the
   unit-level routine it shadows (`src/runtime/block_routine_shadow.rs`,
   gated by the compile-time `CompiledSubDeclPlan::mainline_block`), and a
   call of a unit-level routine (`CompiledCode::outer_is_unit` and declared
   in neither a block nor a routine) installs those unit definitions back
   for the call's extent, then the block's again. The common program pays
   one emptiness check per call. A record goes when its block definition is
   no longer installed (`restore_routine_registry` prunes). An `if`/`else`
   branch that declares a `sub` now runs under `BlockLocalScope`, whose exit
   restores the routine registry, so the branch's routine no longer outlives
   the branch. Not covered: a block `multi`, and a block routine that
   escapes the block and is called after it (rakudo calls the block's).
   An earlier attempt rewrote such a `sub h` into `my &h` plus an anonymous
   routine; name-keyed machinery (lexical-sub aliases, BEGIN-time calls,
   class-body subs) made it fail ~46 t/ files, so it was dropped.
4. **Block `my subset` (#21848).** A block's `my subset` joins the hide set
   of item 2 under its spelling and its type-only key. A routine's parameter
   and return type constraints count as names it reads
   (`compiler/unit_hidden_names.rs`), and the binder resolves and checks a
   parameter's constraint through the frame's static link
   (`with_static_links_honoured`), as it already evaluates a default: the
   constraint is the routine's own name, not a read of the caller's argument
   sources. A block's `my enum` and `my constant` already resolved as rakudo
   does. A unit-level `my subset` shadowed by a block's is not covered, for
   the reason item 2 gives for `my class`.
5. **Remaining (#21848).** The type cases item 2 names (a unit-level `my`
   type shadowed by a block's), block multis and escaped routines need the
   block tier and the unconditional capture of §2 steps 2 and 4, with Red's
   whole-suite measurement.

