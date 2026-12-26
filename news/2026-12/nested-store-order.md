# A store below several subscripts evaluates each of them once, in order

`%h{f}{g} = v` evaluated `v` first and then the subscripts from the last to
the first, and `%h{f}{g} += v` or `%h{f}{g}++` evaluated `f` twice, so
`%h{$i++}{$i++} += 1` read one element and wrote another. Now the subscripts
are evaluated once each, from left to right, and then the value. A variable in
the last subscript of a plain `=` is read when the value is stored, as in
rakudo: `%h{$i} = $i++` stores at the new `$i` (#24340).
