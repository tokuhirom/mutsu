# Qualified parameter types in compile-time errors

When a call such as `f(3)` cannot bind to `sub f(M::C $x)`, mutsu now
rejects it before the program runs even if another package also declares
a class named `C`. Inside `M`, a signature written with `N::C` also names
the full type `M::N::C` in the diagnostic (#25190).
