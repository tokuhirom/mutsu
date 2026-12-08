# A user prefix operator declared tighter than `**` takes a single term

`sub prefix:<!> (Int $x) is tighter(&infix:<**>)` registered the right
level, but the operand was still parsed at the symbolic-unary level, which
includes `**`: `!1**2` ran as `!(1**2)` and gave 3 instead of 9. Such an
operator now takes one tight term and the exponentiation level continues
from the call, so `!1**2` is `(!1)**2`. Exposed by the roast refresh that
dropped the rakudo TODO on `S06-traits/precedence.t`.
