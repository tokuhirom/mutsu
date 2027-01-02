# Calls by a qualified name and of an imported `multi` are faster

A call such as `Pkg::f($x)` looked up on every call whether the package is visible from the
running code. The answer is now remembered, so the call takes the same short path as `f($x)`.
A call of a `multi` that a module imported, and a qualified call of a `multi`, now stay in a
compiled method body instead of leaving it.
