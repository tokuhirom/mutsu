# A supply's promise is driven on a scheduler worker

`Promise(supply {...})` and `await $supply` return a promise at once and drive the supply's
subscriptions in the background until it is done. That drive loop ran on a thread of its own. It
now runs as a `$*SCHEDULER` pool cue, as rakudo taps the supply there (#20184). What the supply
block registered on the calling thread (nested `whenever`s, stream consumers, pending
`whenever $promise` arms) is handed to the worker's interpreter. If no worker can be had at all,
the promise breaks with a catchable `X::AdHoc` instead of the coercion throwing.

`Thread.start` keeps a thread of its own: on rakudo it is a real OS thread, not a scheduler task.
