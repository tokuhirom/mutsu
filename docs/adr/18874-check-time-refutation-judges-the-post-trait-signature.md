# ADR-18874: A CHECK-time refutation judges a traited routine by its signature after the traits ran

- **Status**: Accepted (approved by the maintainer, 2026-12-02)
- Date: 2026-12-02
- Relates to: [#18874](https://github.com/tokuhirom/mutsu/issues/18874) (CHECK-time refutation
  of statically typed calls), `src/runtime/static_refute_check.rs`,
  [ADR-0134](0134-begin-time-prologue.md) §2.1.5 (BEGIN-time effects run before
  the CHECK-time diagnostics)

## 1. Context

Rakudo's optimizer rejects at CHECK time a call it can prove will never bind: `sub f(Int $x)
{}; f("a")` is the compile-time "Calling f(Str) will never work with declared signature (Int
$x)", and nothing in the unit runs. mutsu's `check_static_refutations` reaches the same
verdict from the unit's statements before the mainline runs (#19026, #19041, #19100, #19128,
#19140, #19901, and the scope-aware callee resolution after them).

**The gap: a routine with a user trait is never judged.** A user trait runs at BEGIN time
and can rewrite the routine's signature. Deps' `is injected` does: its `trait_mod:<is>`
reaches each Parameter's `$!flags` through the MOP and sets `SIG_ELEM_IS_OPTIONAL`, so
`handle-request()` binds with its arguments missing. The pass reads the signature as
*written*, so it cannot tell such a trait from a no-op one, and it skips every routine with
a user trait.

Rakudo's optimizer runs after the BEGIN-time traits and judges the signature **as the traits
left it**. So a trait that changes nothing (a no-op `is noop`, a `.wrap`) does not stop the
refutation:

```raku
multi trait_mod:<is>(Routine $r, :$noop!) {}
say 1; sub f(Int $x) is noop {}; f("a")
# rakudo: ===SORRY!=== ... Calling f(Str) will never work with declared signature (Int $x)
# mutsu:  prints 1, then the run-time X::TypeCheck::Argument
```

And a trait that rewrites the parameters' flags as Deps does is **not** refuted: rakudo 2026.11
runs `sub f(Int $x) is opt {}; f()`, with `is opt` setting `SIG_ELEM_IS_OPTIONAL` on every
parameter through the MOP, and fails only in the run-time binder.

In mutsu too, the trait runs in the BEGIN prologue, before the mainline, and the pass's
verdict for a unit with a BEGIN prologue is already held until the prologue and the CHECK
phasers have run (`defer_past_check_phase`, `unit_diagnostics::defer_refutation`). The
verdict is only *computed* before the traits run.

## 2. Decision (proposed)

**A call to a routine with a user trait is judged in two steps.**

1. **CHECK-time candidate (unchanged pass).** The pass judges the call against the signature
   as written, exactly as it judges a routine without traits. A refutation of a traited
   callee is not raised. It is recorded as *conditional*, together with the callee's name and
   the declared signature it assumed.
2. **After the BEGIN prologue (where the deferred report is raised today).** For each
   conditional refutation, the interpreter reads the callee's signature as it stands now (the
   Parameter objects the traits ran on), and compares it with the declared signature:
   - **Unchanged** (same parameters, with the same types, optionality, named-ness, slurpiness
     and defaults): the refutation stands and joins the unit's report (one `X::Comp::Group`
     with the unconditional ones, in source order).
   - **Changed in any way, or not readable**: the refutation is dropped, and the call is left
     to the run-time binder, as today.

Only the routine's own signature is compared. A `.wrap` and a role mixed into the routine
(Deps' `should-not-valudate-injected-params`) do not stop rakudo refuting the call, and do
not stop this one.

**Parameter traits stay out** (`is copy`, `is rw`, `is raw`, `is readonly` remain the only ones
judged). A user parameter trait is what rewrites flags in Deps; the routine-level comparison
would catch that too, but a parameter-trait judgment is not needed for rakudo parity in any
case found so far.

## 3. Consequences

- **Rakudo parity for no-op and wrapping traits**, with no risk for signature-rewriting ones:
  a changed signature is never judged, so the worst case is today's behaviour (a run-time
  binder error).
- **No new phase.** A unit with a user trait has a BEGIN prologue, so its report is already
  deferred past the prologue. Step 2 runs where the deferred report is raised.
- **Cost.** One signature comparison per conditional refutation, O(p) each, after BEGIN. Units
  with no traited refutation pay nothing.
- **A second reader of the signature.** Step 2 reads the runtime Signature, not the AST. It
  needs one conversion from the runtime Parameter representation (whatever a trait's MOP
  write updated) to the comparison's fields. That conversion lives next to the pass and is
  covered by a Deps-shaped test (a flag-rewriting trait: no refutation) and a no-op one
  (refutation).

## 4. Alternatives rejected

- **Judge traited routines statically by proving the trait handler a no-op.** That means
  analysing an arbitrary user routine for MOP writes, which cannot be done soundly.
- **Run the whole pass after the BEGIN prologue.** The pass then judges the post-trait unit,
  but it must also handle every declaration the prologue added or replaced (EVAL, `require`,
  `$*CU`-queued code). Today's pass is exact because it reads only what was written. Making
  only the traited callees conditional keeps that.
- **Keep skipping traited routines (status quo).** A wrong answer against rakudo for no-op
  and wrapping traits (#18874's last open item).

## 5. Open questions

- Where mutsu keeps a Parameter's flags after a MOP write (`$!flags.set_value`): on the
  Parameter object only, or mirrored into the compiled routine's `ParamDef`s. Step 2 must
  read the source the binder reads, so that "unchanged" means "binds as declared".
- Whether a multi candidate with a user trait should take part (step 2 per candidate), or the
  whole multi stays unjudged as today.
