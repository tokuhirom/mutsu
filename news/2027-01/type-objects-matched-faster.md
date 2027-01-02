# Matching a type object against a type is faster when asked again

`$type ~~ Positional`, `when Base` over a list of types and `nqp::istype` of an
attribute nobody has set walked the type's parents and roles every time. The
answer is now remembered, as it already was for instances.
