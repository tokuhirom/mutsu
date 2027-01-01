# Deleting below a lazy array keeps the other elements in place

`@a[1;1]:delete` where `@a[1]` is a lazy array that is not read to its end moved
the elements after the deleted one forward. They stay where they are now.

A negative index in a subscript of several dimensions no longer counts from the
end: `@a[1;-1]` is a `Failure`, `@a[1;-1]:exists` is `False`, `:k`, `:v`, `:p`
and `:kv` leave it out, and `@a[1;-1]:delete` is refused.

Reading and writing `@a[*;0]` and the like no longer copies the rows first when
none of them is lazy.
