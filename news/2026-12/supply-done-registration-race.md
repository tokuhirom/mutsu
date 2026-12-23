# A tap no longer misses the `done` of a supply that finishes while it is being tapped

`Supply.on-demand(-> $s { start { $s.emit(1); $s.done } }, closing => { ... })`
could finish on its worker thread while the tap was still being set up, and the
tap's `closing` or `done` callback then never ran. The producer's `done` now
leaves the supply's state in place until the tap is set up, and a callback is
registered in the same step that checks for `done`.
