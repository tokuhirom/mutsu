# `.subst` is answered by its method row alone

The VM ran its own `method == "subst"` interceptor before the method table.
Its body was already the `Str.subst` row's fast path for a plain pattern and a
literal replacement, so the interceptor's two call sites are gone and the
function is the row's alone (ADR-11276 §9.206). This retires the last of the
VM's name-matching interceptors for `.sort`, `.min`/`.max`/`.minmax`, `.first`
and `.subst`.
