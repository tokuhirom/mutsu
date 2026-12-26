# Targets after an array in a list assignment get what Rakudo gives them

In `(%h<a>, @x, %h<b>) = 1, 2, 3` the array takes the rest, but `%h<b>` was
given a value as well; it is now undefined. A slice or a list of variables
after the array takes its values before the array does, so
`(@x, @a[0, 1]) = 1, 2, 3` leaves `[3]` in `@x`.
