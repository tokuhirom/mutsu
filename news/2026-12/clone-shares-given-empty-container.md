# A clone shares an `@.` attribute that was given an empty list

`A.new(a => @empty).clone` had an `@.a` of its own, so a `push` through one
object did not show in the other, as it does in Rakudo and as it did for a list
with elements. The clone now asks whether the attribute was given or assigned
to, not whether it has elements (#24045).
