Type objects now check the arguments of `.combinations` and `.fmt`
before computing results. `Instant.from-posix(Str)` and
`Instant.from-posix(Nil)` warn at both numeric conversions.
`Slip.tree` passes the whole Slip as one argument to its callback
(#25189).
