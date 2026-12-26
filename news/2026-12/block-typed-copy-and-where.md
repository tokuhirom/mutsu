# Blocks with a typed `is copy` or a `where` parameter cost less to call

Calling `-> Int $x is copy { ... }` or `-> $x where { ... } { ... }`, directly
or from `.map` and the like, no longer builds a full call frame each time.
