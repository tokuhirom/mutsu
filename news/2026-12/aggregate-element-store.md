# Storing an array in a hash element is faster

`%!h{$key} = @x.clone`, and any other store of an Array, List or Hash into an
element of an untyped `@` or `%` container, took the general element store,
which looks the variable up by name many times over. It now takes the short path
numbers, strings and objects already had. In methods that run often, `@x.clone`
and a store into a `%!hash` attribute also run in compiled code.
