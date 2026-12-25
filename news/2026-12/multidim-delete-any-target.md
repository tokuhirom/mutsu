# A multi-dimensional `:delete` works on any container

`%h{"a"; "b"}:delete` deleted only when `%h` was a variable. On an attribute
(`%!h{"a"; "b"}:delete`), an element (`%x<q>[0; 1]:delete`), a sigilless name or
the result of a method it returned Nil and left the data as it was, with no
error. It now deletes from the container the expression gives.

`.{"a"; "b"}` on the topic is a subscript of two dimensions instead of a slice
of two keys, and `{||@path}` and `{**}` also follow a sigilless name.
