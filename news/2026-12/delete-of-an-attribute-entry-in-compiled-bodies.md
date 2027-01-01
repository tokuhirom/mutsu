# `%!h{$k}:delete` in a hot method

The compiler did not tell the specialized body where the attribute is, so
`:delete` on an entry of the object's own hash still left the body on every
call, whatever else the method did. It now carries the attribute's slot.
`$v (elem) @!a` also stays in the body when elements of `@!a` have been handed
out before, as by `@!a[0..1]`.
