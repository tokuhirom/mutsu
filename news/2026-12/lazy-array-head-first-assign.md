# Assignment through `.head` / `.first` writes into a lazy Array

`my @l = 1..*; @l.head = 5` threw "cannot assign through .head", and
`@m.first(* > 3) = 0` silently wrote nothing, because the lvalue rows read only
an Array's reified elements, and a lazy Array has none until it is read. Now
`.head =` reifies the first element and `.first(...) =` reifies one element at
a time until the matcher accepts one, and each then writes into the live array,
as `@l[0] = 5` does. `.tail =` on a lazy Array raises `X::Cannot::Lazy`
("Cannot tail a lazy list"), as in rakudo (#21183).
