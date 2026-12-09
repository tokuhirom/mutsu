# A named-parameter rename takes the light call path

A routine whose signature renames a named parameter (`:color(:$colour)`,
`:color($c)`, a chain such as `:m(:matrix(:$c))`) always took the general
named call path: the light named path's eligibility excluded every named
parameter with a sub-signature, to keep destructuring (`:@a [$first, *@rest]`)
on the general binder. Its named-call plan already matched the alias keys and
bound the leaves, but it also bound the wrapper's own name (`color`) as a body
variable and marked that name, not the leaf, readonly.

The gate now admits a *plain scalar* rename -- no type, default, `where`,
trait or destructuring anywhere in the chain -- and the plan's new
`NamedParamBind::rename` flag binds and marks readonly only the leaves, as the
general binder does. The leaves are also bound by pre-interned symbol, so a
call no longer allocates a `String` per leaf.

On `roast/S06-signature/named-parameters.t`'s hot line
(`sub foo(:color(:$colour)) { $colour + 1 }; for ^N { $s += foo(:color($_)) }`),
callgrind slope over 20k -> 100k iterations: **23,498 -> 6,379 Ir per
iteration (-72.9%)**. Wall clock for N = 1,000,000 went from 2.5 s to 0.45 s,
level with raku (0.39-0.45 s on the same box). Refs #7573.
