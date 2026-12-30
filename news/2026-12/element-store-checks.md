# `++` and nested subscripts check what they store

- `my Array %h; %h<n>++` stored the Int 1 in a hash of Arrays. It is refused,
  also through a parameter, the topic of a loop, `+=` and `»++`.
- `my SetHash %h; %h<n>++` treated the hash itself as a SetHash.
- `$sethash<a><y> = 1` and `$baghash<a><y> = 1` die. They did nothing.
- `%h{1;2} = 3` with a `Map` in `%h` dies. It added a key to the Map.
- `@a»++`, `%h»++` and `++«@a` check the new elements against the element type,
  and store none when one is refused.
- `my Int @a is default(7)` keeps its element type when a closure uses `@a`.
- `@a.first = v`, `.head = v` and `.tail = v` on a native array convert the
  value or refuse it, as `@a[0] = v` does.
- `$%h[0] := 5` is refused; it did nothing.
