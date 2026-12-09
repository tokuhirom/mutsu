# The VM's native fast path no longer special-cases `.REPR`/`.WHERE`

The VM's native method fast path checked by name for `.REPR` and `.WHERE` on a
NativeCall handle before any row. `Mu`'s `REPR` and `WHERE` rows already ask
the handle registry, so the check is gone and every call route reaches the
same rows (ADR-11276 §9.245). Behaviour is unchanged.
