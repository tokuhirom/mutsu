# `@a.Set` and the other `Any` rows no longer fall back to the by-name dispatcher

Retiring the VM's name-matching coercion and list interceptors (ADR-11276)
left the `Any` rows as the only answer for `@a.Set`, `@a.Bag`, `@a.Mix` and
their kin. Those rows are owner-only, so the VM's table lookup did not reach
them, and each call fell back to the by-name dispatcher. That path builds the
receiver's MRO as strings on every call, which made `@a.Set` 2.1 times slower.

The VM's native entry now asks `Any`'s rows itself for a plain built-in
receiver. It uses the same guarded walk as the by-name dispatcher, over the
catalogued MRO of the value's type, with its owners and method name already
interned. `@a.Set`, `@a.Bag` and `@a.Mix` are back within 4% of their cost
before the retirements (#20296).
