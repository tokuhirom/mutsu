# `&Pkg::name = ...` from a routine or closure stays in the package stash

An assignment to a package-qualified code variable, `&Pkg::name = sub { ... }`,
stores the code in the package stash. When it ran inside a routine or a
closure, the stash entry was written (`Pkg::<&name>` saw it), but a later
`Pkg::name()` call or `&Pkg::name` read did not look there, so it failed with
"Could not find symbol '&name'". Three changes fix it:

- **Reads and calls consult the stash.** A `&Pkg::name` read and a
  `Pkg::name()` call now consult the stash, under both the `Pkg::` and
  `GLOBAL::Pkg::` spellings.
- **Assignment works as an argument.** `f(&c = sub { ... })` was a parse error,
  because the argument parser did not accept a `&` assignment target.
- **The stash is written from any position.** An assignment of this kind in
  expression position now stores into the stash, as the statement form does.

Acme::Polyglot::Levenshtein::Damerau installs its routine with
`"{gist(&GLOBAL::Acme::Polyglot::Levenshtein::Damerau::dld = &dld)}"`, and now
passes its tests as on rakudo (REA cluster 54b464b3, #20580).
