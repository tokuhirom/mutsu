# A `Variable` with a role mixed in reaches `Variable`'s rows without a by-name arm

A variable trait handler that mixes a role into its `Variable` (`$v does R`)
kept answering `var`, `name` and `block` through a by-name arm in the method
dispatcher. The mixin dispatch already reaches the wrapped `Variable`'s rows
and accessors for any method the role does not declare, so the arm is gone,
together with a duplicated itemized-`raku` gate in the same function
(ADR-11276 §9.242). Behaviour is unchanged.
