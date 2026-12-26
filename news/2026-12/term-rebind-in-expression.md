# `term := 2` inside an expression is refused while compiling

- `say(t := 2)`, `my $x = (t := 2)` and `[t := 2]` with a sigilless `t`, a
  constant or a type name die with `X::Bind::Rebind`, as the statement `t := 2`
  does.
- `$_ := 5` makes the topic read-only: `$_ = 6` and `.=succ` die.
