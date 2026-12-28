# Ranges with unusual ends in subscripts and `substr`

- `@a[1..True]` reads a `Bool` end as its number; it used to select nothing.
- `.substr` and `.substr-rw` of a range that ends ahead of its start, or that
  starts outside the string, raise an error instead of giving an empty string.
- `(1..Inf) div 5` and the other integer infixes refuse an endless range; `div`
  used to give a meaningless number or an internal error.
- `.trans` with `:squash` uses the first of several equal keys, not the last.
- `/a/ ~~ ""` warns that the regex is coerced to a string and is `True`.
- `.tree(Int)`, `.rotor(Int)` and `.subbuf-rw(Int)` warn about the
  uninitialized value.
