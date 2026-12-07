# Range integer bounds use a method row for rw arguments

The two-argument `Range.int-bounds($from, $to)` candidate now reaches an
interpreter method row. It writes integer bounds through the caller's `rw`
arguments using the existing call-source writeback. The zero-argument
candidate remains a pure row. The VM's separate `int-bounds` name check is
gone. Part of #11276.
