# A traited multi candidate's call is refuted by its post-trait signature

ADR-18874's conditional refutation now covers `multi` candidates with a user trait (#20040). Rakudo refutes such a call at compile time when the traits left the candidates as written:

```raku
multi trait_mod:<is>(Routine $r, :$noop!) { }
say 1; multi sub m(Int $x) is noop {}; multi sub m(Rat $x) {}; m("a");
# ===SORRY!=== ... Calling m(Str) will never work with any of these multi signatures:
```

- **The refutation.** A refutation of a multi call carries each traited candidate it assumed. After the BEGIN prologue, it stands only when each of those candidates' signature is unchanged.
- **One object per candidate.** A trait's `$r` for a multi candidate is now the candidate `.candidates` hands out. It shares the declaration's cell (it was a fresh `Sub` before), and its `Signature` is one object per declaration (`RoutineCell::signature_object`).
  - A trait's MOP edit to a candidate's `Parameter`s is seen by `.candidates` and by the post-BEGIN check, as in rakudo: `$seen === &m.candidates[0].signature`.
- **A rewritten signature.** When a trait rewrote it, mutsu leaves the call to the run-time binder, where rakudo would judge the rewritten signature. That is a recorded divergence (`docs/rakudo-divergences.md` C15, per ADR-18874 §2).
