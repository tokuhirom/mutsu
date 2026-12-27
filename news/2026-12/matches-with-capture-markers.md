# Walks over matches with `<(` and `)>`, and sequences over a Junction

- `:g`, `:x`, `:nth`, `.comb`, `.split`, `.subst` and `s:g///` look for the
  next match where the whole match ended, not where a `)>` closed it:
  `"abcabc".subst(/. <( . )> ./, "-", :g)` is `a-ca-c`.
- `.trans` takes regexes that match the empty text or carry `<(` and `)>`:
  `"abc".trans(/x?/ => "-")` is `-a-b-c-`.
- `s:s///` no longer carries the marks of the matched text over.
- `any(1, 2) ... 5` ends; it ran for ever.
- `Pair.fmt` spreads a list that is the value over the directives, a Pair is
  refused as the weight of a Bag or a Mix, `IO::Path.comb` reports a file it
  cannot open as the other readers do, `.assuming` gives a routine without a
  return type, and a Routine has no `.readonly`.

#25059
