# Faster longest-token ranking in grammars

Three small costs on the path that ranks a proto's candidates at each
position are gone:

- Whether the next character extends the current grapheme cluster is
  answered at once for codepoints below U+0300, and from a small per-thread
  table for the rest.
- What a proto's candidates' first-character sets admit at a character is
  remembered per NFA, instead of asking every candidate's set at every
  position.
- An NFA run asks once, not at every rule call, whether a left-recursion
  seed could be read.

On a fixed-order version of the Armenian number-word benchmark from Anton's
application benchmarks this removes about 6% of the instructions.
