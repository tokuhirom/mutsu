# Classes with a `&` attribute use the fast default constructor

A class declaring an untyped `&` attribute (`has &.integrand`) used to be
built by the general constructor on every `.new`: about 50,000
instructions for a three-attribute class. The native default constructor and
its per-shape kernel now store a `&` attribute's code object as the general
constructor does (no Scalar, `Callable` when unset), so such a class builds
like any other plain class. Math::NIntegrate's `Region.new` was the
motivating case.
