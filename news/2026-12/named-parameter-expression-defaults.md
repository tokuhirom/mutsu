# A named parameter's default expression costs less to run

A default such as `:$tolerance = 2 * $EPS` is evaluated on the frame of the
call when it only combines constants and variables, as a positional parameter's
already was, instead of in a scope of its own. Reading or assigning a module's
`our` variable from the module's own routines also looks the variable up once
instead of twice.

| omitted named argument, `= 2 * $EPS` | before | after |
| --- | --- | --- |
| sub | 2.45 us | 2.15 us |
| method | 3.95 us | 3.5 us |
