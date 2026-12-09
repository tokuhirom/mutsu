# Assigning through a method of a Proxy-returned invocant

`$headers.Content-Type.charset = 'x'`, where `Content-Type` is an `is rw`
method that answers `return-rw Proxy.new(...)`, died with "cannot assign
through .charset on non-instance". A method call decontainerizes its
invocant, so mutsu now FETCHes the Proxy and assigns through `.charset` of
the object it yields.

Assigning `Nil` to an element of an attribute container (`has Str %.p;
$o.p<k> = Nil`) now resets the element to its element type (`(Str)`), or to
`Any` for an untyped container. It used to raise a type check failure.

HTTP::Headers' `t/content-type.t` now passes. `t/hash-like.t` still waits on
#20775.
