# `@a[3;1] = 1` from several threads no longer loses the array

A store through a multi-dimensional subscript took the array out of its variable
while it ran. Another thread that stored at the same time found no array, and the
variable was `Nil` afterwards. The store now leaves the array in place and holds
the same lock as `@a[3][1] = 1` does.

v2.0.0 and v2.1.0 are affected.
