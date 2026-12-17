# Element stores through a computed typed container check the element type

`T.new.h<a> = "x"` on `class T { has Int %.h }`, `f()<a> = "x"` on a routine
returning a `my Int %h`, and `g()[0] = "x"` on one returning a `my @a of Int`
stored the string: the generic element-store op for a target an expression
computed skipped the element type check a store through a variable makes. It
now checks the type the container carries and dies with the same
`X::TypeCheck::Assignment` rakudo raises (#22483).
