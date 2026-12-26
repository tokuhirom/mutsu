# `$obj.attr = $x` is as cheap as `$obj.attr = 1`

Storing through a generated `is rw` accessor had a short path that took only a
constant or a computed value on the right side. A plain variable there, a type
object, an enum value or a block went through the general call: about 38,000
instructions instead of 7,000. All of them now take the short path.
