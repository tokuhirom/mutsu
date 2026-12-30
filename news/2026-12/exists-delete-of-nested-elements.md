# `%h<a>[*-1]:exists:delete` removes the element

- `%h<a>[*-1]:exists:delete` answered `True` and removed nothing.
- `%h<a>[2]:exists:delete` of the last element left a hole; the array is now
  one shorter, as after `%h<a>[2]:delete`.
- `f()[0]:exists:delete` and `%h{key()}[0]:exists:delete` called the routine
  twice.
