# Typed and destructuring blocks in `.map` and `.grep` are faster

A block whose parameter has a type, a `where` clause, `is copy` or a sub-signature
(`@a.grep(-> Int $x { ... })`, `@pairs.map(-> ($a, $b) { ... })`) is now called
without a full call frame, also over the elements an earlier `.grep` returned.
