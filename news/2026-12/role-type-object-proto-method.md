# A method called on a role type object runs the role's proto body

`role F { proto method m(|) { "proto(" ~ {*} ~ ")" }; multi method m(Int $x) { "int $x" } }; F.m(1)`
answered `int 1`, where rakudo answers `proto(int 1)`. The method-call op
looked for a `proto method` on the receiver as it was, the role, and a role
is no class, so it found none; the call was then redirected to the role's
pun class and never checked again. The redirect now runs the pun's proto
body first (#21843).

Trait::Traced builds its events this way (`Event[STORE].^pun.capture(...)`
with the `proto method capture` in a role it does), so a traced `@`
variable's result now prints as `[1, 2, 3]` instead of `$[1, 2, 3]`.
