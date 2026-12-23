# A `whenever` no longer loses values that arrive while it is being tapped

Tapping a `supply` block whose `whenever` listens to a live supplier opened the
source before the block's own tap was in place. A value another thread emitted
in between ran the body, but what the body emitted reached nobody, and a
`.Channel.receive` on the block could wait forever. The block's tap now comes
first. A `Supplier::Preserving` source is tapped once its stored values have
been replayed, so a value emitted meanwhile comes after them instead of ahead
of them, or instead of discarding them (#23271).
