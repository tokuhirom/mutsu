# `.min`, `.max` and `.minmax` are answered by their method rows alone

The VM had its own name-matching interceptors for `.min`, `.max` and `.minmax`
over a plain list. They ran before the method table on the compiled-call path,
the mut-tail path and the `is Array` storage path. Every shape they took
already has a row, and both paths ran the same folds, so the interceptors and
their module are gone (ADR-11276 §9.204).

The rows had one gap, closed with this change. A `:by` block passed
positionally dropped the adverbs after it, so `@a.min(*.abs, :k)` answered the
bare value instead of the index list `(3)` that rakudo gives.
