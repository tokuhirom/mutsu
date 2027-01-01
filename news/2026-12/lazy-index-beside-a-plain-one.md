# `@a[(lazy 0..1), 2]` of a lazy array reads element 2

With a lazy list beside a plain index, an array whose elements were not read
yet was not read up to the plain one: the read answered `(Any)`, `:exists`
answered `False`, and a store or `:delete` moved the elements behind it. The
array is now read as far as each index asks (#25928).
