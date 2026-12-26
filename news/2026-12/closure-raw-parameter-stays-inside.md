# A block's `is raw` parameter no longer shows up in its caller

After `my &c = -> $x is raw { $x }; c(3)`, the caller could see an `$x` of its
own through `EVAL '$x'`. A part of a destructured parameter without a trait is
now read-only as the value of an `is rw` call too, as in Rakudo.
