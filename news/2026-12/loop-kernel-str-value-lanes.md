# Loop kernels assign `Str` values built with `~`

A `while` or counted `for` loop whose body assigns strings built with `~`
(`$t = $a ~ "x"`, `$t = "k" ~ $i`, `$t = $t ~ $sep`) now runs as a native loop
kernel (ADR-22513, stage V1). The kernel keeps each string variable's value in
a lane of its run, joins pieces through the same `str_prim` joiner as `~`, and
stores the final value into the variable once, through the ordinary store. A
bailed iteration hands back the value the iteration began with, so the generic
rerun starts from the same state.

`$t = $a ~ "x"` in a loop went from about 1,930 to about 480 instructions per
iteration.
