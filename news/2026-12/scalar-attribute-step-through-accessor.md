# `$o.n += 1` and `$o.n++` no longer look the attribute up by name each time

Stepping an `is rw` scalar attribute through its accessor made the attribute's
container again and recorded its type on it at every call. A call site now gets
the container straight from the object after the first call.
