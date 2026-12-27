# An element passed to a built-in function costs less

`abs(@a[0])`, `sqrt(%h<k>)` and `max(|@a)` no longer build the function's code
object for each such argument, only to learn that a built-in takes a value and
not the element's container. A routine of the program under the same name is
asked for its signature as before.
