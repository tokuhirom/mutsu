# A subclass method overrides a parent's proto with a body

A parent class's `proto method type() {}` (a proto with its own body, not
`{*}`) was found by the proto lookup's MRO walk even when a nearer class
defined a plain `method type()`, so the parent's empty body answered. The walk
now stops at a nearer non-multi method, as on rakudo.

DNS::Zone's resource records (`proto method type() {}` in the base class,
`method type() { "A" }` per record class) now render like raku (#21106).
