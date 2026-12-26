# `%h.AT-KEY(Any)` reads the entry `%h{Any}` does

- `AT-KEY`, `EXISTS-KEY`, `ASSIGN-KEY`, `BIND-KEY` and `DELETE-KEY` turned an undefined
  key into the text `(Any)`; a subscript, and Rakudo, use the empty text.
- `Int.^type_check(Real)` exists.
- A missing method of an instance of `class C is Array` names `C`, not `Array`, and the
  tip knows the methods of `C`.
