# Comparator closures run on the light closure call

A pointy block such as `-> Mu $x, Mu $y --> Bool:D { &source($x, $y) === Less }`, the shape a
heap or sort comparator often takes, used to take the full closure call on every invocation,
about 18,000 to 33,000 instructions. Four things each sent it there, and none of them now does:

- a core type return spec (`--> Bool:D`, `--> Int`) is checked after the light body, as the full
  call checks it;
- a bare word (`Less`, `Int`) reads its site's memo once a full call has filled it, while that
  memo also holds on the calling scope;
- `===` and `!==` are value comparisons like `cmp`;
- `&source(...)` on a `my &source` the enclosing routine declares and never reassigns reaches the
  captured code value directly.

That comparator now costs about 18,000 instructions including its inner call (it was 33,000),
and on the Grid-graph application benchmark (40×40) the instruction count drops by another 4%.
Part of #18267.
