# Supply stages stop their source, and await refuses non-Awaitables

- A finished stage ends the `supply` block it takes from:
  `supply { for 1..100 { emit $_ } }.head(2)` leaves the block at its third
  `emit`, and `.head` over an endless block returns.
- `Supply.flat` takes one level away from every value, `Supply.sort(*.abs)`
  accepts a key, `.merge`, `.zip` and `.zip-latest` with no other supply answer
  the supply itself, and two supplies of equal values are no longer `===`.
- `Supply.migrate` works over a supply that is not live, and
  `Supply.elems($seconds)` reports nothing before the first window is over.
- `await 42`, `await Any` and `await |()` die, as in Rakudo.
- An atomic operator in a `race for` or `hyper for` body counts in one shared
  variable.
- `Lock::ConditionVariable.new` dies, and an exception thrown by code cued on
  `CurrentThreadScheduler` without a `:catch` leaves `cue`.
