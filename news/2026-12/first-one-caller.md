# `.first` is answered by its method row alone

The VM had its own name-matching interceptor for `.first` over a plain list or
hash. It ran before the method table on the compiled-call path, the mut-tail
path and the `is Array` storage path. The `Any.first` row already answers
every shape it took, with the same scans, so the interceptor is gone
(ADR-11276 §9.205). The row's matcher also sets `$/` for a `Match` result,
which the interceptor's did not.
