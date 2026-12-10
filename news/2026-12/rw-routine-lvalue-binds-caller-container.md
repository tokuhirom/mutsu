# `substr-rw`, `subbuf-rw` and `undefine` lvalues write into the caller's container

`substr-rw($v, 0, 1) = "J"`, `subbuf-rw($b, 0, 1) = Buf.new(9)` and
`undefine($v) = 7` used to hand the runtime only `$v`'s value. The runtime
wrote the result into the env under the name `v` and queued that name for the
call site's by-name writeback drains, which then refreshed the frame slot that
owned it.

The compiler now records `$v`'s slot next to its name, and the VM binds the
variable's own container to the call, the same cell the method form
`$v.substr-rw(0, 1) = "J"` already bound. The routine writes into that
container, and nothing is written back by name. This is part of ADR-19693
stage 5, which moves the builtin writeback sites to containers before the drains
are narrowed to by-name sources only.

One behaviour changes with it: `my Int $i = 1; undefine($i) = "s"` now leaves
`$i` as `Int` when the assignment is refused, as in rakudo; before, it did not.
