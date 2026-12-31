# Cheaper `f(|@a)`

The slip of a plain array in an argument list is built in one step, and an
array is no longer copied out of its variable just to ask whether the callee
binds containers.
