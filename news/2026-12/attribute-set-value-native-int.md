# `Attribute.set_value` wraps a native integer attribute

`$attr.set_value($obj, 255)` on a `has int8 $.d` attribute stored 255.
rakudo wraps it to -1, as any store into a native `int8` does. mutsu now wraps
the value to the attribute's native width, and the native slot stays
assignable afterwards. Binary::Structured's `t/010-basic-numeric.t` now
matches rakudo: it binds a `uint8` byte into an `int8` attribute. That
distribution's array readers still wait on #20783, a Range with a `Real`
object as its endpoint.
