# `done` in a `react` that reads a supply block with a `whenever` of its own

`react { whenever inner() { say $_; done }; whenever $other { ... } }` went on
after the `done` when `inner()` was a supply block that replayed its values
from a `whenever` (a regression of the day before). The `done` was taken for
one of the inner block. It ends the react again.
