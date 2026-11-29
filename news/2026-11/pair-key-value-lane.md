# `.key` and `.value` on a Pair variable skip the mutable dispatch chain

JSON::Fast's encoder reads every pair it writes with `.key.Str` and `jsonify(.value)`. The pair is the topic, a variable, so each call compiles to `CallMethodMut`. Before the tail asked the native method table, each one walked the mutable dispatch chain's thirty-odd receiver probes, which check for Seq and lazy receivers, junctions, failures, QuantHash carriers, shaped arrays and user overrides. That came to about ten thousand instructions for a field read.

A new lane (`vm_pair_accessor_lane`) runs the chain's own tail, `try_native_method`, for a call no probe would have answered differently:

- `.key` or `.value`, with no arguments, no modifier and no quoting;
- on a plain `Pair` value that is not a QuantHash weight carrier;
- with no declaration that shadows the built-in, no augment of `Pair`, no wrap chain, no user `^find_method` and no binding shared between threads.

A Pair subclass, a mutable Bag's pairs, and a hash pair whose value is written through `.value` keep their own behaviour.
