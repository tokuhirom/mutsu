# `callsame` in a subclass of IO::Handle reaches the built-in method

A method of a subclass of `IO::Handle`, `IO::CatHandle` or `IO::Path` can defer
to the built-in one with `callsame`, `callwith` and `nextsame`. It called itself
again until the stack was full.
