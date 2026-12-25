# `* .. "c"` runs up to the string again

A range from a bare `*` to a string compares as strings (`'b' ~~ * .. 'c'`), and
a slice of a range up to an excluded open end, such as `(^3)[0 ..^ *]`, stops at
the last element. `Uni.new` flattens its arguments as `*@codes` does, so
`Uni.new(@codes xx 10)` works.
