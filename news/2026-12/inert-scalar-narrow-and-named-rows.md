# `$str.Str` on a plain scalar is answered by its row at the call site

A zero-argument method call on a plain `Str`, `Int`, `Num`, `Rat`, `FatRat`,
`Complex` or `Bool` is answered straight from the call site by the method
table's row, once the site's memo knows it (`vm_scalar_row_front`,
`method_table::invoke_on_inert_scalar`). That path took only rows of the
simplest handler kind, `Pure`. `.Str` is a `Named` row (an `Int` reads
`:superscript` and `:subscript`), so every `$str.Str` and `$int.Str` was
turned away there and went through the method-site lane's full call. So did
every row that binds only some argument values (`Narrow`).

Both kinds need no interpreter, so the inert-scalar path now runs them too,
with no named argument, exactly as the full call does; a `Narrow` or `Named`
row that does not bind the arguments still declines to the full call.

JSON::Fast escapes every hash key as `str-escape(.key.Str)`, about 3,000
`.Str` calls per `bench-json-fast-encode` workload. With the JIT on (profiling
builds, `BENCH_DET=1`, warm, one workload measured as the difference between
a one- and a three-workload run, on top of #19794): 231.2M to 227.7M
instructions per workload, -1.5% (#8673).
