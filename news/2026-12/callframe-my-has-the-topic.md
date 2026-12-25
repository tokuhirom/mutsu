# `callframe(N).my` has the topic

`callframe(1).my<$_>` answers the caller's `$_`, and `$/` and `$!` are there
too; before, all three read `Any`. Assigning to `callframe(1).my<$_>` works. A
default value of a parameter is a call frame of its own, as in Rakudo: there
`callframe(1)` is the routine and `callframe(2)` its caller (#24259).
