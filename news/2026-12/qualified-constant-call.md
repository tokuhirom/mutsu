When a package declares both a constant `O` and an `our sub O`, a call
like `M::O(5)` now applies the constant to the arguments. A non-callable
constant raises the usual missing `CALL-ME` error. The routine remains
available as `&M::O(5)` (#24254).
