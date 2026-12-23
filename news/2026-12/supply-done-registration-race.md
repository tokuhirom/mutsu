# A tap no longer misses the `done` of a supply that finishes while it is being tapped

`Supply.on-demand(-> $s { start { $s.emit(1); $s.done } }, closing => { ... })`
could finish on its worker thread between the tap's "is it done yet?" check and
the registration of its `closing` and `done` callbacks, and those callbacks then
never ran. The tap now looks again after registering them.
