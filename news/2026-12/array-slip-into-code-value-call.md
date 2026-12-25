# Calling a code value with a spread array is cheaper

`&g(|@args)` copies the elements of an ordinary Array or List once instead of
three times, and asks the callee whether it binds a container without copying
the callee first.
