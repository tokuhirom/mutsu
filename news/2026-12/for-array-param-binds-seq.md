# A `for` loop's `@` parameter binds a Seq as a List

`for ($seq,) -> @it { for @it { ... } }` ran the inner loop once, with the
whole Seq as its item. A `for` loop's `@` parameter now binds an itemized or
plain Seq through `.cache`, as a signature's `@` parameter does, so `@it`
iterates its elements (python::itertools' `product`).
