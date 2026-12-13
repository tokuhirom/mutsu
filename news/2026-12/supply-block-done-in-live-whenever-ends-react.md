# done in a supply block's live whenever ends the react tapping it

A `supply` block whose `whenever` over a live `Supplier` called `done`
completed the block, but a `react` tapping it never ended:
`supply { whenever $end.Supply { done } }` left the react waiting forever
(#21767). The react had flattened the block's `$end` tap into its own
subscriptions, and its drive loop never asked a supplier-backed subscription
whether the block owning it had completed.

It now does: once the block's done promise is kept, the taps it holds are
done too. FireFly's SSE stream, which ends this way, no longer hangs.
