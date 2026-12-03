# A traited routine's call is refuted by the signature its traits left

The CHECK-time refutation of statically typed calls skipped every routine with a user trait, because a trait runs at BEGIN time and can rewrite the signature. Rakudo's optimizer runs after the traits and judges the signature as they left it. mutsu now does the same (ADR-18874, #18874):

```raku
multi trait_mod:<is>(Routine $r, :$noop!) { }
say 1; sub f(Int $x) is noop {}; f("a");
# ===SORRY!=== ... Calling f(Str) will never work with declared signature (Int $x)
```

- **Conditional refutations.** A call to an `only` sub with a user trait is judged against the signature as written. The refutation is held as conditional, naming its callee and the declared parameters.
- **The post-BEGIN check.** Where the unit's deferred refutations are reported (after the BEGIN prologue and the CHECK phasers), each conditional one is checked against the callee's signature as it stands now. It stands when nothing is bound to `$!signature` and every `Parameter` keeps the `$!flags` word, name and type the declaration gives it. It then joins the unconditional ones in one report.
- **Rewriting traits.** A trait that rewrote the signature, through `$!signature` or a parameter's `$!flags`, leaves the call to the run-time binder, as in rakudo. A `.wrap` leaves the call refuted.
- **Not judged yet.** A `multi` candidate with a user trait is still not judged (#20040).
