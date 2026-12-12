# Numeric/Real parameters on the light call paths, and a UInt multi-dispatch fix

`Numeric` and `Real` parameter constraints (with or without a smiley) now stay
on the light call paths, like `UInt` already did: a built-in number is answered
inline and every other shape goes to the type matcher, so the answer is always
the general binder's. A `UInt:D` / `Numeric:D` candidate typed routine such as
Math::Polynomial::Chebyshev's `chebyshev-t-trig` no longer drops to the general
binder on every call. A b-spline basis loop from Quantile-regression went from
933M to 686M instructions.

Multi dispatch also answers a non-negative `Int` against core `UInt` without
running the subset's `where` machinery, and the per-key multi caches no longer
treat `UInt` as a nominal type:

```raku
multi m(UInt:D $k) { "u" }
multi m(Int:D $k)  { "i" }
my $n = -3;
say m($n);   # i
say m(5);    # u (was i: the -3 call cached the Int:D winner for every Int)
```

`param_nominal_base` read `UInt` as a nominal type, so a negative argument
"excluded" the `UInt` candidate and made the family's winner look like a pure
function of the argument types; and the stage program answered a smiley'd
subset (`UInt:D`) once per key as if it were nominal. Both now treat `UInt` as
the `Int` refinement it is.
