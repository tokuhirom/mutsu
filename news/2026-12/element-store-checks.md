# `++` and nested subscripts check what they store

- `my Array %h; %h<n>++` stored the Int 1 in a hash of Arrays. It is refused,
  also through a parameter, the topic of a loop, `+=` and `»++`.
- `my SetHash %h; %h<n>++` treated the hash itself as a SetHash.
- `$sethash<a><y> = 1` and `$baghash<a><y> = 1` die. They did nothing.
- `%h{1;2} = 3` with a `Map` in `%h` dies. It added a key to the Map.
