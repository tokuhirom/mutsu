# Method calls on a `$`-held hash take the method-table lane

A built-in method call on a hash variable (`%h.elems`, `%h.keys`) is answered
by the method-table lane at its call site. The same call on a hash held in a
scalar (`my $h = %h; $h.elems`) was refused there: an itemized hash has no
dispatch shape, because `.raku` reads the itemization to print the `$`. Every
such call ran the whole `CallMethodMut` path instead, about 4x the cost of the
`%h` form.

The lane now classifies its receiver before the site cache is consulted
(ADR-21132 D5): an itemized hash is read through to its plain `Hash`, as the
full path's receiver step already does, except for the methods that observe
the container itself (`.raku`, `.perl`, `.item`, `.self`, `.VAR`).

`$h.elems` went from 14.2k to 3.7k instructions per call, and `$h.keys` from
18.2k to 7.8k (release, callgrind), level with `%h.elems` (3.5k) and
`%h.keys` (7.6k) (#22219).
