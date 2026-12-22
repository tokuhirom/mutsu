# An attribute's `is default(...)` argument is evaluated once

`has $.a is default([])` evaluated its argument again for every `.new`, so a
side effect repeated and each instance got an object of its own (#23043). The
value computed when the class is composed is now every instance's starting
value, as in Rakudo. An attribute a role declares still evaluates it per
instance.
