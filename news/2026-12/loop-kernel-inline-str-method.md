# Loop kernels inline leaf methods that join `Str`s

A loop that stores what a leaf method joining strings returns
(`$t = $o.m()` with `method m { $!v ~ "x" }`) now computes the method inline
in its loop kernel (ADR-22513, stage V2). The kernel reads the `Str`
attribute in place under the object's lock, joins it through the same
`str_prim` joiner as `~`, and writes the result straight into `$t`'s lane. A
value that is not a plain `Str`, or a registry change from another thread,
bails the iteration to the ordinary call.

That loop went from about 2,700 to about 710 instructions per iteration;
mutsu now runs it at 0.6-0.9x of rakudo's time (#22481).
