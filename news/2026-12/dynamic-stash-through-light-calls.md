# `DYNAMIC::<$y>` finds the variable through any chain of calls

With `sub r { DYNAMIC::<$y> }`, a call of `r` from a sub with parameters or
from a block answered Nil instead of the file's `$y`.
