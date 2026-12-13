# ADR-21433: A variable's `.VAR` identity survives its boxing

- **Status**: Proposed
- Related: ADR-0057 (`.VAR` reflection identity is the shared cell's
  address), ADR-0032 (container capture across closure boundaries), ADR-0025
  (captured scalar cells), #21433 (the carrier), #9237 (binding cells).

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

### D1. An own-frame `.VAR` target that its frame boxes is boxed at its declaration

When a frame compiles `.VAR` on one of its own plain `$` locals (no args, no
modifier, a bare `Expr::Var` target), and the same frame's compile also asks
for that local to be boxed later, the compiler adds the local's slot to the
decl-site boxing request (`needs_cell_ref_capture_slots`, honoured by
`box_decl_local_cell` at `SetLocal`). "Asks for it to be boxed later" means
any of:

- closure-creation boxing (`needs_cell_locals`, `loop_local_vars`);
- named-sub write boxing (`needs_cell_named_sub`).

The slot then holds its cell from the first statement on. Every `.VAR`, in
any frame and before or after the closure is created, derives its id from that
one cell (ADR-0057 D2), with no new runtime mechanism.

The decision is made at compile time, from sets the compiler already computes
in the same pass, so no cross-frame guess is made at run time (the hazard
ADR-0032 §3 and ADR-0057 reject). The cost is one cell allocation moved
earlier, for variables that were going to get a cell anyway. A variable that
its frame never boxes keeps the per-frame cache and no cell, exactly as
ADR-0057's rejected-alternative paragraph wants.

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

### D3. The `.VAR` producers share one id derivation

Several sites build a `.VAR` reflection:

- `methods_mut_dispatch.rs`'s `VAR` branch;
- `vm_call_method_ops.rs`'s `ContainerView` path;
- element views (`reflected_element_cell_id`).

D2's peel lives in one helper that all of them call, so a later fix cannot
cover one producer and miss another. Element `.VAR` already follows the
shared element cell, and it keeps doing so.

## 3. Consequences

- `my $a; $a.VAR.WHICH; my &c = { $a = 5 }; $a.VAR.WHICH` agrees, in the
  declaring frame and in every closure that reads `.VAR`.
- `.VAR` after `:=` names the bound container, as in rakudo.
- Variables with no own-frame `.VAR` are unaffected: no new boxing and no
  perf change on the paths ADR-0025's `#2749` gate protects. The new trigger
  needs both a `.VAR` call and an existing boxing request on the same local.
- Run-time-only boxing stays outside D1, because the compiler cannot predict
  it:
  - `cell_eval_captured_caller_lexicals`, where an `EVAL` captures caller
    lexicals;
  - the method-inherited scalars at the top of `box_captured_lexicals`;
  - `box_locals_for_reflective_capture`.

  A `.VAR` taken before one of these still changes identity afterwards (§5).

## 4. Alternatives considered

1. **The cell inherits the id the first `.VAR` minted**, through a `WhichId`
   on `ContainerCell` or a side table keyed by the cell. This covers run-time
   boxing too. Rejected as the main mechanism for two reasons:
   - the side table must find "the `.VAR` this slot had" when the slot is
     boxed, which is again a by-name lookup in a frame's cache;
   - a `WhichId` field adds 8 bytes to every cell for a rare reflection.

   It remains the fallback if §5 turns out to matter.
2. **Box on the first `.VAR` at run time.** That `.VAR` call would have to
   rebind the slot and every capture already made of it. The closures created
   earlier hold the old value, which is the cross-frame consistency problem
   ADR-0057 avoided by deciding at compile time. Rejected.
3. **Box every own-frame `.VAR` target at its declaration.** This is simple,
   but ADR-0057 already rejected it: most `.VAR` calls reflect a local that
   nothing captures, and they would pay a cell for no identity benefit. D1's
   extra condition ("the frame boxes it anyway") removes that cost.

## 5. Open questions

- Do run-time-only boxings (`EVAL` capturing caller lexicals, dynamically
  registered methods) occur after a `.VAR` in practice? If a dist or a roast
  file shows it, take alternative 1 for those paths only.
- `@`/`%` variables: `.VAR` on an aggregate already reflects the aggregate
  itself, whose `WhichId` survives boxing. Nothing is planned for them unless
  a case shows otherwise.
