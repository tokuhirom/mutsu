# Registering `role X::Comp` no longer builds 160 exception classes

When a role is registered, its lexical captures are handed on to the classes
that composed it earlier (#13358). Loading `Test` registers CORE's
`role X::Comp`, which ~160 built-in `X::Comp::*` exception classes compose.
Since #19834 a class with no attribute to receive a capture is left alone,
but finding that out still built each class from the catalogue, at about 5k
instructions apiece. A catalogue row now says whether its class declares
attributes of its own, so the check needs no build. Only the attribute rows
do; every `X::` and core row is built with none, which a unit test pins.

`mutsu -e 'use Test'` runs ~0.83M fewer instructions (#19821).
