# The elements behind a `Proxy` are reached through every name

`my $l := $p` with a `Proxy` in `$p` now stands for the same thing: `$l[0] = 9`,
`+=`, `:=`, a slice and the rest store into what the `Proxy` holds. Before, the
store replaced the `Proxy` in `$p` with a new array, and its value was lost.

An element read through a `Proxy` is also a container where one is asked for:
`my $m := $p[0]`, `f($p[0])` for `\h` and `is rw`, `\($p[0])`, `cas($p[0], …)`,
`$p.AT-POS(0)`, and the loops `for @$p`, `for $p[]`, `for $p.list` and `for |$p`.
Those died with "Cannot assign to an immutable value" or changed nothing.
