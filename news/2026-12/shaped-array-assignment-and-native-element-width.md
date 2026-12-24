# Shaped arrays copy on assignment, native elements keep their width

Assigning a shaped array to an array of another shape now throws
`X::Assignment::ArrayShapeMismatch`, and one of the same shape is copied: the
two arrays shared their rows when the assignment was in a sub, went through a
sigilless alias or stored an attribute (`has @.x[2;2]`). A plain array takes
the elements as a flat list. Shaped attributes keep their shape in `BUILD`, in
`@!x = ...` and through the accessor.

Every store into a native array wraps to the element's width (`my int8 @a[2];
@a[0] = 300` is 44), and an integer over 64 bits is refused instead of stored.
A `Num` power that rounds to zero is an `X::Numeric::Underflow` failure,
`"...".uint32` reads a string of any length, and the `utf32` type exists
(#23510).
