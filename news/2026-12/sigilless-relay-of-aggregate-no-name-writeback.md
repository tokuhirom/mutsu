# A sigilless parameter relaying an array or hash writes nothing back by name

ADR-19693 stage 4: `sub o(\h) { i(h) }` given `@a`, where `i` takes `\h` too,
hands `i` the same array node that `o`'s `h` holds. Every mutation, and every
`h = LIST`, which is a `STORE` in place, already reached `@a` through that
node. The binder still queued a by-name exit writeback from `i`'s `h` to
`o`'s term (`rw_bindings` `("\h", "\h")`). Array::Sorted::Util's
`inserts` → `finds` relay is this shape.

The writeback was dropped already for an `@`/`%` source that the parameter
holds by node (#20807). That rule now covers a sigilless term source too. The
node check decides as before: a term bound to anything other than the very
node the parameter holds keeps the by-name route.
