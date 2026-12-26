# A sub of a sibling block, and a constant beside a scalar

Two blocks next to each other can each declare a `sub f`. A closure in the
second one called the first one's `f` when a string in the block mentioned a
call such as `"f(3)"`.

`yy = 5` in a sub or method, with `constant yy` or an enum value `yy` around it,
is refused. It used to write to a `$yy` when there was one.
