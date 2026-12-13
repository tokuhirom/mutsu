# A replayed finite Supply runs its on-close callbacks

A `Supply.from-list` source replayed into a `whenever`, in a `react` or in a
`supply` block, never ran its `.on-close` callbacks, though its tap is closed
once the replay ends (#21768). FireFly's `sse-response` learns that its
upstream event stream ended from exactly such a callback, so its body never
completed.

The callbacks now run when the replay is over. Inside a react they run from
its drive loop, once the block's other `whenever`s are tapped, so a callback
that emits to one of them is seen.
