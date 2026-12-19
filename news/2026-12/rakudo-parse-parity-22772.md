# 24 more variants of the #22656 constructs parse as Rakudo does

kfly8 generated about 2,600 variants of the #22656 constructs and kept the 26
that Rakudo 2026.11 parses and `mutsu-syntax` rejected (#22772). Two already
parsed on main. The other 24 now parse and run as they do on Rakudo:

- A `given`, `while` or `until` block whose signature has more than the one
  bound parameter (`while COND -> $a, $b? { }`, `given 1 -> $x, $y? { }`). The
  block is called with the one value, and its signature binds it.
- `given gather take 1 for 1 -> @c { }` and `given do 1 for 1 { }`: a
  statement prefix's modifier no longer swallows the `given` block.
- `for ... -> [[$b]]` (a nested destructuring pattern) and `for ... -> |c`.
- The `S` metaoperator over a sequence (`1 S... 2`, `* S... 2`), which now primes
  a bare `*` as rakudo does. `* S&& 2` no longer warns.
- The negate metaoperator on word logicals (`1 !or 0`, `!xor`, `!and`) and under
  `X`/`Z` (`X!and`, `X!&&`, `X!or`, `Z!||`).
- `$a %%= 2` and `$a [%%]= 2`. `[%%]` now folds to the left, as rakudo's
  `infix:<%%>` (left associative) does, instead of chaining.
- v6.e's `last [9]` / `next [9]`, `keys -> { }` / `values` / `pairs`, and
  `(react { })` in term position.
- The RakuAST view of `use Encode:from<Perl5> <encode decode>` and
  `use lib:from<Perl5>` keeps the `:from` colonpair on the module name.

A `for` loop's `|c` capture still binds the element instead of a `Capture`
(#22777).
