# Blocks that read `$_` are cheaper to call with an argument

`my &f = { $_ + 1 }; f(1)`, and a block handed to a routine that calls it with
one argument, no longer set up the full frame of a routine call. They now cost
what the same block with a named parameter does.
