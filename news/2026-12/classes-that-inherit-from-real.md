# A class that inherits from Real has its methods

- `class M is Real { method Bridge { ... } }` has `floor`, `log`, `Numeric`,
  `sqrt` and the other methods of `Real`. Only the trigonometric ones worked;
  a class that says `does Real` had them all (#23388).
- `sqrt`, `log2`, `log10`, `roots` and `exp` with a base, called as routines,
  take such an object. `sqrt($m)` answered `NaN`.
