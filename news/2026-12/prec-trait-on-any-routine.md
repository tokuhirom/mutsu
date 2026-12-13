# `is equiv` / `is tighter` / `is looser` record `.prec` on any routine

A precedence trait on a routine whose name is not an operator's was dropped:
`my sub op($a, $b) is equiv(&infix:<~>) { }` and the anonymous
`sub ($a, $b) is equiv(&infix:<~>) { }` both answered `{}` for `.prec`. They
now answer rakudo's `{dba => concatenation, prec => r=}` (#21405). `is tighter`
and `is looser` mark the level (`t@=`, `v:=`), and `is assoc<right>` alone gives
`{assoc => right}`. Unlike an operator-named routine, a plain one takes no
`assoc` from an operator category, as on rakudo.

This matters to a `sub EXPORT` that binds such a routine under a computed
operator name (`'&infix:<' ~ 'z' ~ 'z>' => &op`): the importer now parses the
operator at the bound routine's own precedence, so `1 zz 2 + 3` is `1|5`
instead of dying on a numeric conversion. The anonymous-sub lowering of the
RakuAST frontend, which refused a precedence trait, records it too.
