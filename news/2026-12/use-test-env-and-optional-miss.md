# `use Test` skips three pieces of wasted work

Three costs of every `use Test` that did nothing useful (#19821):

- **`%*ENV`** ran the full `val()` on each environment value to find the `IntStr`s. A value that
  starts with a letter (other than `I`, `N`, `i`) or with punctuation no numeric literal starts with
  (`/usr/bin`, `~/x`) is now a plain `Str` without parsing. In a container with 191 variables this
  was 0.86M → 0.50M instructions.
- **A `.?method` call's own miss** built the full `X::Method::NotFound` message, including the
  "Did you mean" suggestions (0.40M on the first miss), and then answered `Nil`. Test's `END` does
  `.?close` on its unset handles. The suggestions are now skipped when the miss is the optional
  call's own (same method name, same receiver); an inner miss of a found method keeps them.
- **Deferred exported declarations** built their export alias keys with one `format!` per spelling,
  and every recorded export interned `EXPORT`, `EXPORT::ALL` and `EXPORT::DEFAULT` again.

`mutsu -e 'use Test'` on a release build (callgrind instructions): 21.19M → 20.10M with 191
environment variables, 19.48M with an empty environment.
