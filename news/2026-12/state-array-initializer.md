# `state` arrays check and convert their initializer

`state int8 @a = 1, 300` kept `300`, `state Int(Str) @a = "3"` kept the string,
and `state Int:D @a = 1, Nil` was accepted: the elements of a `state` array's
initializer are now checked, converted and wrapped as those of a `my` array.
`state @u = @shaped` takes the elements of a shaped array, not its shape, and
the unset elements of `state int8 @a[2]` are `0`.

A hash assigned to a shaped array (`my @a[1] = %h`) gives its pairs.
