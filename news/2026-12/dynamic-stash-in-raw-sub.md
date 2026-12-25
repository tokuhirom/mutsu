# `DYNAMIC::<$x>` as the result of an `is raw` sub

An `is raw` or `is rw` sub whose result is `DYNAMIC::<$x>` answered `(Any)`. It finds the variable
of its callers now, or fails with `X::Symbol::NotDynamic` for one that is not dynamic (#23948).
