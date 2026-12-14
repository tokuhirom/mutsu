# Constructing a class with a TWEAK no longer copies the caller's whole scope

The constructor lane collapsed the caller's scoped env into one flat map
before it ran a class's `BUILD`/`TWEAK` or a non-literal attribute default:
a copy of every visible name, about 18,500 instructions per construction.
A method frame starts as a new scoped env each call, so a method that builds
one object per call (`LeftistHeap`'s `HeapNode.new` on every insert) paid the
whole copy every time.

The general `CallMethodMut` path has not flattened for a long time. The lane
was the last place that still did. A submethod body runs as a compiled
method in a scoped child of the caller's env, and a closure created in an
attribute default flattens what it captures at its own capture site. So the
lane now leaves the caller's env as it is.

The frame-write log existed only to repair what that collapse broke: it told
a collapsed frame's own writes apart from its callers' (#7630, #20424,
#22018). With nothing left that collapses a live frame that way, it is
removed too (`src/frame_write_log.rs`, `Env::frame_writes`,
`flattened_for_frame`, `retain_frame_writes`).

Grid-graph's a-star path search (Raku-Application-Benchmarks, grid 30 vs 45)
went from 5.92G to 5.69G instructions (-3.8%) (#22118).
