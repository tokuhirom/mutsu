# A method object's arity, count and candidates come from its rows

`.arity`, `.count`, `.candidates` and `.dispatchees` of a method object (from
`.^find_method` or `.^lookup`) are answered by `Code`'s and `Routine`'s
method rows instead of a separate copy in the instance fallback (ADR-11276
§9.220). A `Submethod` object now answers `.arity`/`.count` as in Rakudo.
