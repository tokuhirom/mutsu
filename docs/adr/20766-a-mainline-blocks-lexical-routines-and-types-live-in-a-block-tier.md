# ADR-20766: A mainline block's lexical routines and types live in a block tier, which a unit-level routine never sees

- **Status**: Proposed (2026-12-13)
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
   statements declare a `my sub`/`my multi`/`my method`, a `my class`/`role`/
   `grammar`/`enum`/`subset`/`constant` type, or a `my` operator, is compiled
   with a block tier. Every other block is compiled as today. This is the
   whole cost decision: the tier exists only where a declaration needs it,
   which is rare in hot code and never in the benchmark bodies.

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
   declarations. A routine declared inside the block is not unit-level: its
   frame links to its capture of the block (the per-activation capture
   ADR-12529 A1 already builds under its latch), so it keeps seeing the block.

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

- A `t/` file checked against rakudo: the three shapes of §1; the block
  calling its own `h`; a routine declared in the block calling `h`, called
  from inside and (escaped as `&r`) from outside the block; a `my class` used
  as a type constraint inside the block and from a unit-level routine;
  `state` in the block's routine across two runs of the block; `&h.wrap`
  inside the block; `EVAL 'h()'` inside the block.
- The full `t/`, the roast whitelist (`S02-names`, `S04-declarations`,
  `S06-routines`, `S12-class`), and the Cro and Red batteries, which declare
  `my sub` in `supply`/block bodies.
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

- Whether a block-declared routine's frame always links through its capture
  of the block outside A1's latch, or whether this ADR must make that capture
  unconditional for blocks that open a tier (the likely answer, since the tier
  exists only for them).
- Whether a `my` operator declared in a mainline block can use the same tier,
  given that operator candidates are looked up through the lexical operator
  table (ADR-8751), not by plain name.
