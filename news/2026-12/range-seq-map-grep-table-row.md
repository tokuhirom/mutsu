# `Range.map` and `Seq.grep` answer from the method table

`Any`'s list methods reach the closed `Range` and `Seq` shapes only by an
audit: Rakudo's `Any` declares them as `self.list.METHOD`, and the table admits
a closed shape to a row only once its handler is known to read that shape. The
list held `List`, `sort`, `head`, `join` and the rest, but not `map` or `grep`.

So `(1..3).map(...)` missed the table in the VM and fell through to the general
tail of `try_compiled_method_or_interpret`, the by-name dispatcher. That is the
slow-path ratchet's widest site (#20195), and `map` and `grep` are among the
methods that reach it most.

`map` and `grep` are now audited for `Range` and `Seq` alone. Their handler
(`dispatch_map_method` and its `grep` twin) reads those shapes' elements, and
keeps a `Seq`'s consumption and an infinite `Range`'s laziness. The other
closed shapes keep the interpreter's receiver normalization.

`(^5).map(* + 1)` run 20,000 times went from 0.157 s to 0.102 s in a release
build. A `.map` chained after a lazy `.grep` is a pipe stage of its own, and
still takes the general entry.
