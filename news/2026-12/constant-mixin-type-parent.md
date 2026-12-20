# A constant bound to a mixin type is a valid parent

`constant T = Foo.^mixin(R); class Sub is T { }` died with "'Sub' cannot
inherit from 'T' because it is unknown". The parent is now the class the
mixin type object constructs, as in rakudo: `Sub.^mro` is
`(Sub Foo+{R} Foo Any Mu)` and `Sub.new.hi` runs `R`'s method (#22942).
