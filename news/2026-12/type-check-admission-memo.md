# Cheaper repeated type checks and typed-attribute constructions

Three per-call costs in parameter binding, return and assignment type checks
and object construction are now paid once:

- The instance type-check memo used to work out, on every check, whether a
  type name could key it. It asked whether the name had a smiley, then made
  five string-keyed registry probes for subsets, enums, classes and roles,
  then interned the name again for its scope lookup. The registry half is now
  remembered per type spelling until the registry changes, and the scope half
  takes the interned name. For a registered package-qualified class, the name
  resolution also skips its own registry probe.
- Whether a typed `$` parameter's binding keeps the argument's item
  container depends only on the type's spelling and the core type catalog.
  It is now remembered per spelling instead of walking the catalog type's MRO
  on every call.
- A typed `%`/`@` attribute (`has Node %.children`) now joins its element type
  with its smiley once per class shape. It used to walk the MRO and join on
  every construction, and it built its error-message name even when nothing
  failed.

`ML::TriesWithFrequencies`' `trie-create` on 1,000 words runs 5% fewer
instructions (#21074).
