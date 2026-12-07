The `Any` positional late rows now pass their operation directly to the
shared array implementation. This removes a second method-name dispatch for
multidimensional `*-POS` calls while preserving dynamic calls, shaped-array
bounds, native-array refusals, and writes through shared element storage.
