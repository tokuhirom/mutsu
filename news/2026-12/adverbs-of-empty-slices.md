# Adverbs of `<>` and of slices that name nothing

- `%h<>:exists`, `%h<>:delete` and the other adverbs work behind `<>`, which is
  the slice of every key, as `%h{}` is. `%h<>:exists` was a compile-time error,
  and `%h<a><>:delete` answered the hash and removed nothing. `%h<>:k`, `:v`,
  `:kv` and `:p` answer a List.
- A nested part of an array slice that names or finds nothing leaves nothing in
  the answer: `@a[(), 0]` is `(5,)` and `@a[(2, 3), 0]:p` is `(0 => 5,)`. An
  empty list stood there, and `$_++ for @a[(), 0]` died on it.
- An undefined value is one place with nothing in it: `$n[*]:exists` is
  `(False,)` and `$n[1..*]:exists` is `()`. The endless range gave thousands of
  answers. `$n<a>:exists:p` is `()`.
