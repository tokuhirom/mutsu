# A named argument a core method does not know is ignored

`$object.raku(:z)`, `$exception.Str(:z)`, `Less.ceiling(:z)`,
`Blob.reverse(:z)`, `Buf.splice(:z)` and `Num.new(:z)` answer as without the
argument. `(4i).atan` and `(0.5i).acotan` are on the right side of the branch
cut, the hyperbolic functions of a `Complex` agree with rakudo to the last bit,
and `Order.isa(0)` is `True` (#25154).
