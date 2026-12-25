# Calls through a `&g` parameter stop looking `&g` up for each argument

Whether an argument is handed over as a container depends on the routine that takes it. For a call
through a `&g` parameter or a `my &g`, mutsu found that routine by name for every argument that is an
array element or a slip. It now reads the variable's own slot, as the call itself does (#23853).

`g(|@args)` takes about half the time (2.1 to 1.1 µs), and Anton Antonov's Quantile-regression
benchmark goes from 7.2 to 6.7 s.
