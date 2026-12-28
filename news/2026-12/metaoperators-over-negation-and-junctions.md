# Metaoperators: negated Bool operators, `=>=`, and junctions under `X&&`

- `$x =>= 5` and `@a X=>= 3` assign pairs. `!?|`, `!?&`, `!?^`, `[!R%%]` and
  `[!R==]` parse and run.
- `!` before an operator that has no Bool answer (`1 !+ 2`, `1 !min 2`,
  `1 !.. 2`) is refused while compiling, with rakudo's text. So is a hyper
  around a bare metaoperator (`(1,2) »Z« (3,4)`).
- `X`, `Z` and the routine form of `&&`, `||`, `//`, `^^`, `and`, `or`, `xor`
  take a junction whole: `(0|2) X&& 5` is `(5)`, no longer a junction of
  answers. `before` and `after` thread, and chain over rows of three lists.
