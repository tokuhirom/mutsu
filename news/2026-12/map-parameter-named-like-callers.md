# A `.map` parameter with the name of a caller's parameter can be written

`@c.map(-> $x is rw { $x *= 2 })` died with "Cannot assign to a readonly variable
or a value" when a routine further up the call stack had a parameter `$x`. The
same held for `.grep` and `.first`, and for an `is copy` parameter.
