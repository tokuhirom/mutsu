# Binding a variable to an element is cheaper

`my $x := @a[$i]` and `my Str $x := @a[$i]`, with a subscript computed at run
time, used to run the general binding path after the subscript. The bind now
seats the element's container in the variable directly when nothing else is
pending, and the binding type check accepts a value of exactly the declared
builtin type (`Int`, `Str`, `Num` or `Bool`) without the full match. An
untyped bind in a loop costs about 7,600 instructions per iteration instead of
9,500, and a `Str`-typed one about 9,800 instead of 13,400.

An `if` branch that declares its own `my` also no longer forces every outer
variable it touches to be mirrored by name on each store; only the branch's own
declarations and the outer variables they shadow are. Together, Text::CSV's
`getline` costs about 3.5% fewer instructions per row.
