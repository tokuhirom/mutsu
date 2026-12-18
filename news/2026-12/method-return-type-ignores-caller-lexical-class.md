# A method's return type ignores a caller's same-named `my class`

`method grow(--> Node:D)` now always checks against the `Node` its own
declaration sees. Before, a caller's block with its own `my class Node` could
make the return check resolve `Node` to that inner class, once a module
routine such as Test's `ok` had run, and refuse the method's own `Node`
instance (#22631).
