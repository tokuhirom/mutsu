# A Junction passed through a method object threads

`C.^lookup('m')($obj, any(1, 2))` died with a type check failure for an `only`
method. It now threads over the Junction as `$obj.m(any(1, 2))` does, by the
parameters of the method the object stands for.
