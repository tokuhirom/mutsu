# Attribute hash and array element stores go through the attribute slot

ADR-18356 D2 gave a private aggregate attribute (`%!h`, `@!a`) a slot that
container ops address, but element stores and element `++`/`--`
(`%!h{$k} = v`, `@!a[$i] = v`, `%!h{$k}++`, `--@!a[$i]`) were still compiled
by name. Each one resolved the attribute again, snapshotted it into the
frame's environment before the op and mirrored it back to the cell after it
(#18356).

These ops now take the attribute slot as their target. Before the op the
slot is refreshed from the instance's cell, and the frame's binding of the
name is pointed at the same container (the general store still resolves its
base by name, and with no binding it would autovivify a fresh container and
store that over the attribute). The element is written in place, so a holder
of the attribute's hash, a closure and other threads see it; the cell is
written only when the op rebound the slot. `++`/`--` step the element in the
slot.

Measured on a release build, per method call (callgrind instructions; the
call itself is about 9.7k): `%!h{$k}++` 26.5k -> 18.5k, `@!a[0] = 1`
19.9k -> 14.9k, `%!h{$k} = 1` 41.3k -> 37.2k. The hash store still runs the
general element store; a lean lane for attribute slots is a follow-up.
