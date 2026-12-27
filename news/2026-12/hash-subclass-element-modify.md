# `$h<k> += 1` on a Hash subclass no longer calls its `ASSIGN-KEY`

In rakudo only a plain `$h<k> = v` calls `ASSIGN-KEY`. `+=`, `++`, `//=` and
`($h<k>, $y) = …` write into the container that `AT-KEY` answers. mutsu called
an overridden `ASSIGN-KEY` for them too.

A method that is not `is rw` and ends in `callsame` or `self.AT-KEY($k)` handed
out the place of a missing key, so that a caller could store through it. It now
answers a value.
