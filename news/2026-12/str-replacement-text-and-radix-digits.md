# Replacements, endless counts and radix lists

- `"abcabc".subst("a", Str)` was the empty string. The replacement warns and is
  empty, and the rest of the text stays: `bcabc`. The same holds for a block
  that answers a type object or `Nil`.
- `S:g:m/$/x/` and other substitutions that match nothing at the end of the
  text under `:m` never ended.
- `.subst(5, ...)` ignored `:nth`, `:x` and a replacement block. `:nth(3, 1)`
  reads the list up to the first match that is missing, and `:c(-1)` and
  `:pos(-1)` find nothing.
- A range without an end is a count of `Inf`: `.split(",", 0..Inf)`,
  `.words(1..*)`, `.comb`, `.lines`, `.head`, `.substr(0, 0..*)`.
- `:2[1..3]`, `:2[1, 1.5]`, `:1[...]`, `:0[...]` and `:2[]` work; an array beside
  other digits is its number of elements, and a text that is no number throws.
- `:10<.5>` is a malformed radix number, `lc(/a/)`, `lines(*)` and the like have
  no such method, and there is no routine `codes`.
