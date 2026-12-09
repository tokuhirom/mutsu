# A mixed-in `Str` changes the `gist` of a number or a date, not of a list

`(42 but role { method Str { "S!" } }).gist` answered `42`; Rakudo answers
`S!`, because `Numeric.gist` and `Dateish.gist` are `self.Str`. The other way
round, `(<1 2> but S).gist` answered the role's `Str` where Rakudo keeps
`(1 2)`. One helper now names the values whose `gist` is their `Str` (the
numbers, `Instant`/`Duration`, `Date`/`DateTime`), and both mixin paths follow
it (ADR-11276 §9.237).
