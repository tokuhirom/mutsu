# Stores into typed and native array elements are fast in loops

`@a[$i] = $v` on a `my int @a`, `my num @a` or `my Int @a` now runs like the same store into an untyped array when the value fits the element type as it is. A value that has to be wrapped, coerced or refused takes the general path, as before.
