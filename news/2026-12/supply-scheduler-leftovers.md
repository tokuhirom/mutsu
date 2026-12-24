# On-demand supplies in a nested `whenever`, and schedulers of their own

- A `whenever` on an on-demand supply whose producer emits from a `start` block
  gets every value and closes the supply once, also when it is set up inside
  another `whenever`. Some of the values were lost before.
- Every `CurrentThreadScheduler` has its own `uncaught_handler`, and its `loads`
  is always 0.
- `[$channel.list]` reads the channel to its end, `Supply.grab` hands over all
  values at once, and the exception a string breaks a promise with has that
  string as its `.payload`.

A `react` that replays a list (`whenever Supply.from-list(1, 2) -> $i { … }`)
waits for the sources its bodies tap: it used to end first, and lose the last
values of a `whenever` inside that one. Two `whenever`s on one `Supplier` in the
same `react` each get what is emitted after they were tapped; with an `emit`
between them the second one got nothing, and the `react` could hang.

Part of #23525.
