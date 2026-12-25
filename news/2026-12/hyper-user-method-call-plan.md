# `@objects».method` uses the call plan of `.method`

A hyper call of a user-defined method without arguments, such as `@!fields».Str`, resolved the method from scratch for every element. It now replays the call plan that a plain `$object.method` call uses.

A nested or class-scoped `sub` also no longer writes the class body's `my` variables back into its caller's environment after each call when they did not change.
