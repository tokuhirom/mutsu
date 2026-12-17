# `$c ~~ CArray[num64]` answers from the instance's class

NativeCall modules test their arguments with `$x ~~ CArray[num64]` on every
call (`Math::DistanceFunctions::Native` asks it up to five times per distance).
The right side is a mixin type object, `CArray` with the parameterized role
composed onto it, and the match took it apart into its base and its roles on
every call and checked the instance against each part, the role part by
walking the class's composed roles and re-parsing their spelled arguments.

An instance created from such a type object is an instance of the class that
the type object creates its instances as (the class `nqp::create` picks for
it). When the instance's class is exactly that class, the match now answers
True without taking the type apart. Any other left side (another
parameterization, a plain `Array`, the bare base class) keeps the full check.

Measured with callgrind on a loop of `$c ~~ CArray[num64]` for a
`CArray[num64]` instance: 30,000 to 20,000 instructions per match. About 9,000
of what remains is evaluating `CArray[num64]` itself, through the
`postcircumfix:<[ ]>` that `use NativeCall` imports (#21074).
