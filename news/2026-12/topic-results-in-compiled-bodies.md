# `{ $_ > 1 ?? $_ !! 0 }` runs in compiled bodies

A `.map` or `.grep` block that may answer with `$_` itself, or that tests it
with `%%`, now runs in the compiled body of the method or sub around it, like
the blocks that only compute with it.
