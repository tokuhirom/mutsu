# Reductions apply the list rule once and ignore slipped named arguments

Five differences found while fixing the fez sweep of 12-24 (#23470):

- `[+] ((1, 2),)` is 2: the single-argument rule reads the operand's elements
  once, and a list that is the only element stays one value. Operators that
  take a list themselves (`max`, `min`, `Z`, `X`, the set operators, `andthen`)
  still read that list, a range included, and `[...]`, `[x]` and `[&&]` answer
  as rakudo does for one argument.
- `[+] 1, |%h` ignores the pairs of `%h`: a slipped hash, pair, capture or
  match passes named arguments, and a reduction takes none.
- `M::v($x)` asks the `where` of `our proto v`, as the unqualified call does.
- `has Str %.v{EF}` keeps the key type as the declaring package names it, so
  `$obj.v{M::EF::Err}` works from another package.
- `.^add_method('m', &f.assuming(3))` and `.^add_method('m', { $_ })` call the
  code object they are given: the assumed arguments and the block's topic were
  left out.
