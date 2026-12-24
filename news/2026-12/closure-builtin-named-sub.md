# A lexical sub named like a built-in stays the callee of a closure

`-> { sub elems { 7 }; (1, 2).map({ elems() }) }` gave a lazy list whose block
called the built-in `elems` once the enclosing block had returned. The closure
now keeps the sub it was written with, as it did for other names (#23668).
