Chains of list methods answer as in Rakudo (#24841).

- `(1..6)[0]:exists` and `(1..*).kv[0]:exists` are `True`: a positional
  `:exists` reads a Range or a lazy list as far as the index goes.
- `.grep` with `:k`, `:kv` or `:p` on a `gather` or another list that is read
  as it is needed no longer gives an empty list, and numbers the elements of an
  endless one as they come. `.rotate`, `.pairup`, `.slice`, `.collate`,
  `.Capture`, `.fmt`, `.minpairs` and `.maxpairs` read such a list too.
- `(1..4).lazy.kv` and the other stages over a list marked lazy are lazy.
- `(1, (2, 3), 4).Map` reads the list as `Map.new` does.
- `:p`, `:k`, `:kv`, hyper operators, `.nodemap` and `.duckmap` treat a Slip as
  a list and give a Slip.
- `.sort` with a mapper does not call it for a single element,
  `.categorize` and `.classify` keep `1` and `"1"` apart, a Range between Bools
  counts numbers, and `.collate` refuses what `coll` has no candidate for.
