# A type's header precedes its body in nested code

In `sub f { my class C is logged { BEGIN say "body" } }`, the handler
for `is logged` now runs before the body prints, even if nobody calls
`f`. This order also holds for class expressions and for a class inside
a package in a block. A later `BEGIN` can refer to the lexical class
without running its ordinary initializers (#23411).
