# Calls answered by `FALLBACK` are faster

A method call that ends in the class's `method FALLBACK` no longer asks every
built-in method first: once a name has gone there, later calls of it on that
class go straight to `FALLBACK`, until a method table changes.
