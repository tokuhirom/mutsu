# Junctions thread at every level

- A method on a junction that holds junctions threads through them:
  `(1 | (2 & 3)).list` is `any((1,), all((2,), (3,)))`. The inner junction
  counted as one item before.
- `any(1, 2)>>.succ`, `-«any(1, 2)` and `(1, 2) »+» any(1, 2)` answer a junction
  of Lists, not a List of junctions.
- `//`, `//=`, `orelse`, `andthen` and `with` ask whether the junction is
  defined: `all(1, Int) // 5` is `5`.
