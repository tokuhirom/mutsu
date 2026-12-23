# Subscript stores on instances of `is Array` and `is Hash` classes

With `class A is Array { }; my $i = A.new(1, 2, 3)`, only a store at a plain
index reached the inherited elements. `$i[*-1] = 9`, `$i[0, 1] = 5, 6`,
`$i[1..*] = ...`, `$i[1][*-1] = 5` and `$i[2;0] = 9` were lost or died,
`:delete` did nothing, and `:=` and `for` worked on copies. They now do what
they do on a plain Array, for a variable, an attribute and an element alike;
`$h<a b> = 1, 2` on an `is Hash` instance makes two keys (#23244).

- `.list`, `.eager` and `.cache` of such an instance answer the instance.
- `$i ~~ (1, 2)` and `(1, 2) ~~ $i` compare the elements, and `'a' ~~ $h` looks
  for the key.
- `$_++ for $x[0, 1]` writes the elements of a plain Array held in a scalar.
