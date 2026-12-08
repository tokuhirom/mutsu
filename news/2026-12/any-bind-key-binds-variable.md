# `Any.BIND-KEY` on an undefined scalar binds the caller's variable

`my $a; $a.BIND-KEY("a", $b)` vivified `$a` to a Hash but stored `$b`'s
current value, so a later `$b = 65` did not show through `$a<a>`. The
vivified hash now binds the variable itself, as `Hash.BIND-KEY` does and as
rakudo answers. Exposed by the roast refresh that dropped the rakudo TODOs on
`S32-basics/xxKEY.t`.
