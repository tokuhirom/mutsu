# A named sub in a `gather` reads the body's `state` variables

`gather { state $v = 1; sub named { $v }; take named }` took `Any`: the sub was
compiled as one of the program's top level, whose outer scope is the program,
and so passed over the body it is declared in (#24036). Its outer scope is now
the body.
