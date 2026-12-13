# Faster block calls that take an object

A pointy block or closure called with an instance or a type object (a
method passing `self` to a callback, `-> $obj, $v { ... }`) now binds its
parameters through the light closure path instead of the general signature
binder. A block parameter defaults to `Mu`, so there is no implicit `Any`
check to run. A callback called with `self` from a method costs about a
third fewer instructions per call.
