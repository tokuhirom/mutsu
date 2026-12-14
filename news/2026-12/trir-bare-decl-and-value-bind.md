# Typed routines admit `my $s;` and `$s := value`

The typed routine tier (TRIR) declined any routine that declared an untyped
scalar without an initializer (`my $s;`) or rebound one with `:=`, so such a
routine ran entirely on the untyped VM. These are ordinary shapes in
`nqp::`-style code (#10958). The first two were also declined with no
recorded reason, so `MUTSU_TRIR_WHY=1` printed "an unrecorded construct".

Now `my $s;` stores `Any`, as the untyped compiler does. `$s := EXPR` is
compiled when it cannot alias a container: the right-hand side is a literal,
a read-only parameter, or an expression with a native result. A later write
to the rebound scalar declines the routine, because that write dies in Raku.
A bind to a variable still declines, now with a named reason. In Raku,
`$s := $i` on a `my int $i` aliases `$i` and sees its later writes, which a
TRIR slot cannot model.

Measured on a release build (callgrind instructions), the issue's routine
`a` (an `nqp::while` count loop that also declares `my $s;`) costs 189
instructions per iteration, down from 3,311 on the untyped path.
