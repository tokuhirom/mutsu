# Methods that pass their arguments on with `|c` are cheaper to call

`method new(|c) { self.bless(|c) }` and other methods with a trailing `|c` now
use the fast method call. The capture still holds the caller's variables
themselves, so an `is rw` parameter behind it writes them.
