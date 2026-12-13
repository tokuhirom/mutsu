# ADR-21433: A variable's `.VAR` identity survives its boxing

- **Status**: Accepted (2026-12-14, by tokuhirom)
- Related: ADR-0057 (`.VAR` reflection identity is the shared cell's
  address), ADR-0032 (container capture across closure boundaries), ADR-0025
  (captured scalar cells), #21433 (the carrier), #9237 (binding cells),
  #22042 (run-time-only boxing, the remaining divergence).

## 1. Context

Rakudo gives a variable one container for the variable's whole life, so
`$a.VAR` and its `.WHICH` never change unless `:=` rebinds the name to
another container:

```raku
my $a = 1;
my $before = $a.VAR.WHICH;
my &c = { $a = 5 };           # an escaping closure that writes $a
say $a.VAR.WHICH eqv $before; # rakudo True, mutsu False

my $b = 2;
$a := $b;
say $a.VAR.WHICH eqv $b.VAR.WHICH;  # rakudo True, mutsu False
```

mutsu reports the identity of whatever holds the variable *at the moment
`.VAR` runs*, and that holder changes during the variable's life.

- **Before boxing.** A plain slot has no object to name. The first `.VAR`
  builds a reflection `Instance` with an id from the process-global counter
  and caches it per frame under `__mutsu_var_meta::<name>`
  (`methods_mut_dispatch.rs`, `set_var_meta_value`).
- **After boxing.** Once the slot becomes a shared `ContainerRef` cell, ADR-0057
  D2 builds a fresh `Instance` whose id is the cell's address
  (`ContainerCell::identity_id`). That is the right identity, but it is not
  the one the earlier `.VAR` reported.
- **After a rebind.** `$a := $b` puts a binding cell `B` in `$a`'s slot. `B`
  holds `$b`'s container `C` (`binding_cell_of`, `vm_register_ops.rs`). Reads
  and writes peel `B`, but the `.VAR` id comes from `B` itself, so `$a.VAR`
  and `$b.VAR` differ.

In the first example, `box_captured_lexicals` boxes `$a` when the escaping
closure is created (trigger (B), `needs_cell_locals`), after `.VAR` already ran
on the plain slot. ADR-0057 closed the cross-frame half of this: a `.VAR` in
a *nested* frame registers a container-capture edge, so the owner boxes the
variable at its declaration. It deliberately left a `.VAR` in the *owning*
frame unboxed. In isolation that is correct, because such a variable never
gets a cell. The gap is the variable that a `.VAR` in its own frame reflects
*and* some other mechanism boxes later in the same entry.

## 2. Decision

### D1. An own-frame `.VAR` target that an escaping closure of its frame captures is boxed at its declaration

The rule is slot-addressed, like ADR-0032's: it names one declaration, never a
spelling.

1. **Record the reflected slot.** When a frame compiles `.VAR` on one of its own
   plain `$` locals (no args, no modifier, a bare `Expr::Var` target), the
   compiler records the slot that the target resolves to (`local_map` at that
   point) in a new per-code list of reflected slots.
2. **Record the captured slot.** When an escaping closure is attached, its
   captured names are already resolved to the parent slots they refer to
   (`upvalue_parent_slots`, from the same `local_map`).
3. **Decide in the post-emission analysis.** The analysis that builds the
   name-keyed `needs_cell_locals` (`CompiledCode`'s needs-cell pass in
   `opcode.rs`, `sorted_by_name(needs_cell)`) also intersects the two slot
   lists. A slot qualifies only when both hold:
   - it is a reflected slot;
   - it is the parent slot that an escaping closure resolved for a name in
     `needs_cell`.

   Each qualifying slot is added to `needs_cell_ref_capture_slots`, so
   `box_decl_local_cell` boxes it at its `SetLocal`.

The decision is made at compile time, after emission, from data the compiler
already records, so no cross-frame guess is made at run time (the hazard
ADR-0032 §3 and ADR-0057 reject). Because both sides are slots, shadowing is
safe:

```raku
{ my $x; $x.VAR }
{ my $x; my &c = { $x = 1 } }
```

The first `$x` is reflected but not captured, and the second is captured but
not reflected, so neither declaration on its own asks for the box. A boxing
request is honoured per slot, though (`box_decl` checks
`needs_cell_ref_capture_slots` at each `SetLocalDecl` of the slot), and the
compiler gives same-named locals of sibling blocks one slot, as it does above
(`--dump-bytecode` shows `slot: 0` for both). So when one sibling's `$x` is
reflected and another's is captured, every declaration of that slot is
boxed. ADR-0032's requests behave the same way. A cell reads and writes as the
slot does, so this costs only an allocation. Telling the declarations apart
would need a per-declaration request, which neither ADR has.

The cost is one cell
allocation moved earlier, for a variable that was going to get a cell anyway
when the closure was created. A variable that no escaping closure captures
keeps the per-frame cache and no cell, as ADR-0057's rejected-alternative
paragraph wants.

Named-sub write boxing needs no rule here: `needs_cell_named_sub` locals are
already boxed at their declaration (`box_decl` in
`vm_var_assign_set_local.rs`), so their `.VAR` identity is stable today.

### D2. `.VAR` peels a binding cell to the container it holds

When the `VAR` dispatch derives the reflection id from the variable's raw env
or slot entry, it first peels any binding cell with the same walk reads and
writes already use (`value_cell_of`). The id is then that of the container
the name is bound to, so `$a := $b; $a.VAR.WHICH eqv $b.VAR.WHICH`. This also
needs `$b` to have a cell. `:=` already gives the target one, because `B`
holds it.

The per-frame `var_meta_value` cache must not hand back an `Instance` built
before the rebind. Its validity check, which today compares the recorded
descriptor `name`, also compares the id the current binding derives. A
mismatch rebuilds the `Instance`, the way a renamed binding already does.

Two current behaviours already match rakudo and must not change:

- `$a := $b; $a.VAR.name` is `$b`;
- `my $x := 5; $x.VAR` is the value itself (`Int`), with no container.

Both are pinned by the implementation's tests.

### D3. The `.VAR` producers share one id derivation

Several sites build a `.VAR` reflection:

- `methods_mut_dispatch.rs`'s `VAR` branch;
- `vm_call_method_ops.rs`'s `ContainerView` path;
- element views (`reflected_element_cell_id`).

D2's peel lives in one helper that all of them call, so a later fix cannot
cover one producer and miss another. Element `.VAR` already follows the
shared element cell, and it keeps doing so.

## 3. Consequences

**Benefit.**

- `.VAR.WHICH` agrees before and after an escaping closure is created, in the
  declaring frame and in every closure that reads `.VAR`.
- `.VAR` after `:=` names the bound container, as in rakudo.

#21433 was found internally: no distribution or roast file fails on it, and
`=:=` already answers correctly. The visible effect is the `.VAR.WHICH`
string. For example, a hash keyed by `.VAR.WHICH` collects one key for the
variable instead of two. That is still worth a small change made at compile
time, and the trade should be visible to the maintainer.

**Cost.** It is limited to frames that call `.VAR` on a local that an escaping
closure captures:

- A non-empty `needs_cell_ref_capture_slots` turns `box_decl` on for every
  declaration in that frame (`!code.needs_cell_ref_capture_slots.is_empty()`).
  That adds one `contains` scan per declaration there.
- The boxed slot leaves the env-free and decl-lane fast paths
  (`env_free_decl_slots.rs`, `vm_decl_lane.rs`).

No file under `benchmarks/` uses `.VAR`, so no benchmark row can move. The
implementation PR confirms this with a `scripts/bench-det.sh` run.

**Remaining divergence.** Run-time-only boxing stays outside D1, because the
compiler cannot predict it:

- `cell_eval_captured_caller_lexicals`, where an `EVAL` captures caller
  lexicals;
- the method-inherited scalars at the top of `box_captured_lexicals`;
- `box_locals_for_reflective_capture`.

```raku
my $m = 1; my $w = $m.VAR.WHICH; EVAL q[my &n = { $m }]; say $m.VAR.WHICH eqv $w;
# raku True, mutsu False (before and after this ADR)
```

This is a bug, not a deliberate divergence, so it is tracked as #22042
rather than in `docs/rakudo-divergences.md`. Alternative 1 below is the
likely fix there, applied only on those run-time paths.

## 4. Alternatives considered

1. **The cell inherits the id the first `.VAR` minted**, through a `WhichId`
   on `ContainerCell` or a side table keyed by the cell. This covers run-time
   boxing too. Rejected as the main mechanism for two reasons:
   - the side table must find "the `.VAR` this slot had" when the slot is
     boxed, which is again a by-name lookup in a frame's cache;
   - a `WhichId` field adds 8 bytes to every cell for a rare reflection.

   It remains the candidate for the run-time-only boxing paths (#22042).
2. **Box on the first `.VAR` at run time.** That `.VAR` call would have to
   rebind the slot and every capture already made of it. The closures created
   earlier hold the old value, which is the cross-frame consistency problem
   ADR-0057 avoided by deciding at compile time. Rejected.
3. **Box every own-frame `.VAR` target at its declaration.** This is simple,
   but ADR-0057 already rejected it: most `.VAR` calls reflect a local that
   nothing captures, and they would pay a cell for no identity benefit. D1's
   extra condition (an escaping closure captures the same slot) removes that
   cost.
4. **Key D1 by name** (any reflected name that is also in
   `needs_cell_locals`). Rejected: a name can own several slots in one frame
   (shadowing blocks), and boxing every same-named slot reopens the
   sibling-block hazard that ADR-0032 closed by being slot-addressed.

## 5. Open questions

- `@`/`%` variables: `.VAR` on an aggregate already reflects the aggregate
  itself, whose `WhichId` survives boxing. Nothing is planned for them unless
  a case shows otherwise.
