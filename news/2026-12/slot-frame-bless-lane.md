# A slot frame's `self.bless` takes the bless lane

A class method such as `method make() { self.bless }` runs in the slot
frame once it is planned. The slot frame turns the method's zero-argument
`CallMethodMut` on `self` into a plain `CallMethod` on the value. That
`CallMethod` had no bless lane, so every warm call walked the native-method
cascade to reach `bless`: the receiver step, the method table and the
built-in shadow checks.

The `CallMethod` site now answers a slot frame's `self.bless` from the bless
lane. The lane's memo was installed by the method's own `CallMethodMut`, and
the rewrite is that same call. Any other `CallMethod` is refused.

`C.make` with `method make() { self.bless }` went from 26.7k to 15.6k
instructions per call (callgrind, release build).
