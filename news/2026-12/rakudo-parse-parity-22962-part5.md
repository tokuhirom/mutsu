# `my (...)` groups written as a full signature (#22962, part 5)

A declarator group may now use any signature form, as in Rakudo 2026.11:
`my (**@a) = 1, 2`, `my (+@a)`, `my (:$a!)`, `my ($a!)`, `my (|c)`,
`my ([$a, $b])`, `my (\a is raw)`, `my (:a($b))`, `my ($a --> Int)`,
`my ((:$b, :$c))` and `my (Pair $p (:$key, :$value))`. Like rakudo, the
signature's variables are declared and list-assigned in order. `of TYPE`,
`does ROLE` and `will PHASE { }` after the group parse too; `of` types every
variable, and `does`/`will` are read and not yet applied.
