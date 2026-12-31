# `my sub`s without parameters are called faster, and callees get the caller's variable

A `my sub` declared inside a routine and called without arguments took a slower
path than one with a parameter. It now takes the same one (#23855).

The typed engine that runs small routines passed a copy where Rakudo passes the
variable itself. Inside a sub, `substr-rw($s, 0, 1) = "J"` and
`undefine($s) = 4` left `$s` unchanged, an `is raw` parameter could not be
assigned to, a `|c` capture forwarded a value instead of the variable, and
`my %h is SetHash` made a plain `Hash`. All of them now match Rakudo.

`push @a, ...` and the other array subs called in a nested sub also lost their
change once the program had run a thread, when the code came from a RakuAST
tree; the array itself is changed now.
