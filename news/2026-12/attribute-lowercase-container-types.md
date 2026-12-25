# `has @.b is buf8` declares a buffer attribute

The container type an attribute's `is` trait names may be a lowercase one: a
sized buffer (`buf8`, `blob16`, `utf8`) or a class of the program. It may carry
a definedness smiley (`is Map:D`), and class-level attributes (`my @.b is
buf8`) take it too. `.new` now stores its argument through the `STORE` of a
container class that has one, and refuses it for a class that has none.
`Blob.STORE` reports that a `Blob` is immutable.
