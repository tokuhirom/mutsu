# A `subbuf-rw` store with a Callable count dies, as on rakudo

`$b.subbuf-rw(1, *-2) = Buf.new(7)` inserted `7` at index 1 instead of failing (#21229). The store
read its element count with `to_int`, which turns a `WhateverCode` into 0, so the window was empty
and the assignment became an insertion. Rakudo's store unboxes the count to a native int and dies
with `This type cannot unbox to a native integer: P6opaque, WhateverCode`.

mutsu now refuses a Callable count the same way, in both the method and the routine form, and
leaves the buffer untouched. The read form (`$b.subbuf-rw(1, *-1)`) still resolves a Callable end,
as rakudo's does.
