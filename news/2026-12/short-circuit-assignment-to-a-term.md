# `//=`, `||=` and `&&=` on a sigilless term

- `sub f(\a) { a //= 4 }` writes the caller's variable or creates the missing
  element; it used to store nothing.
- `my \e = 5; e //= 4` and `constant K = 5; K //= 4` keep the value instead of
  dying: nothing is stored when the left side is kept.
- `class C { }; C //= 4` dies, as a store into a type object does.
