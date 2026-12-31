# `:delete`, `(elem)`, Junction comparisons and `.words.elems` in hot methods

Four things made a hot method leave its specialized body on every call and
finish in the ordinary frame. They now run in the body:

- `%!h{$k}:delete`, on the object's own hash or on one the method made;
- `$v == any(1, 2, 3)` and the other numeric comparisons with a Junction, and
  the truth of the answer;
- `$v (elem) @!a`, for plain values;
- `.elems`, `.head`, `.first` and `.tail` of a Seq that nothing else holds, as
  in `$s.words.elems`.
