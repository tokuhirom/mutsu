# A variable trait that calls `$v.var` twice hooks one container

A variable trait handler that reads a scalar's descriptor through one
`$v.var` call and binds a custom one through another (Trait::Traced's
`nqp::bindattr($v.var, Scalar, '$!descriptor', D.new(:descriptor(nqp::getattr($v.var, Scalar, '$!descriptor'))))`)
missed the initializer of an `our` scalar in a package body. The handler is
declared outside the package, so it cannot see the variable by name: each
`.var` read a different store and answered a fresh reference.

The trait op now puts the scalar's cell on the `Variable` object it hands the
handler, and `.var` answers that cell before any by-name read, so every call
reaches the container the initializer stores into (#21984).
