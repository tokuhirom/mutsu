# More regex spellings

- `a **:2..4` parses: the colon keeps the quantifier from giving anything back.
- `<+ws>`, `<+ident>`, `<+ww>` and `<+wb>` in a class call the rule instead of
  matching one character.
- A `&&` before the first term of a regex, a group or a `||` branch is dropped,
  as a `&` was.
- A bare `:p` or `:c` after a `:g` match goes on behind its last match (#23669).
