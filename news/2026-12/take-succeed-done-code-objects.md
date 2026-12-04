# `&take`, `&take-rw`, `&succeed` and `&done` are rakudo's multi code objects

The last dynamic control-flow routines of ADR-20164 are now setting rows with
rakudo's protos and candidates: `&take.candidates` lists `:()`, `:(\value)` and
`:(|)`, and `&succeed` and `&done` carry their `--> Nil` candidates. Called
through a code value, each acts on its caller's gather, topicalizer or supply,
as the direct call does.

Three bugs surfaced along the way and are fixed with it:

- `succeed(5, 6)` left only `5`. It now leaves the List `(5 6)`, as rakudo's
  `succeed(|)` candidate does.
- `take-rw v` of a sigilless `\v` parameter took a copy. It now takes the
  caller's container, as `take-rw $x` already did.
- A multi called through a code value (`my &h = &q; h(@a[0])`, or a lexical
  proto returned from a block) never handed an element over as its container.
  So a raw `\v` or `is rw` candidate died with "Cannot modify an immutable
  Int". Now the container is passed when any captured candidate binds that
  parameter raw.
