# `once` and computed parameter defaults are cheaper

A `once` that already ran is found by a small key instead of a string built on
every pass. A default such as `$y = $x + 1` is computed in the frame of the call
instead of a separate run.
