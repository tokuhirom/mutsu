# The root stash lists an unsigiled key once

`GLOBAL::{"a"} = 1` used to list the key twice in `GLOBAL::.keys`, as `a` and as
the scalar `$a`, because the root stash's `our`-store scan spelled every bare
store key as a scalar without consulting the term mark the store sets. At the top
level, a keyed `OUR::{"a"} = 1` store also listed a spurious `OUR` member: the
literal pseudo-variable key it keeps in the env was read as a sub-package named
`OUR`. Both listings now match rakudo (#20913).
