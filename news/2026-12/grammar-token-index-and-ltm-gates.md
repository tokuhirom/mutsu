# Faster grammar token resolution and LTM gates

Two costs that dominated the grammar-heavy Armenian-number-parsing benchmark (#22676):

- The per-generation index of proto variants (`token foo:sym<…>`) sorted each prefix's keys with a
  comparator that looked both keys up in the token table on every comparison. Each key's
  declaration order is now read once while the index is built, which takes the rebuild from about
  34M to about 14M instructions on that run.
- The first-character gates that let a proto or a `|` skip the NFA asked "does a multi-character
  grapheme cluster start here?" once per candidate on non-ASCII text. The answer is now shared by
  all candidates at one position.
