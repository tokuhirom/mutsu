# On-demand supplies in a nested `whenever`, and schedulers of their own

- A `whenever` on an on-demand supply whose producer emits from a `start` block
  gets every value and closes the supply once, also when it is set up inside
  another `whenever`. Some of the values were lost before.
- Every `CurrentThreadScheduler` has its own `uncaught_handler`, and its `loads`
  is always 0.
- `[$channel.list]` reads the channel to its end, `Supply.grab` hands over all
  values at once, and the exception a string breaks a promise with has that
  string as its `.payload`.

Part of #23525.
