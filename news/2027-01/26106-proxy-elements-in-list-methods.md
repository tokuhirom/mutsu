# List methods read `Proxy` elements

- `.grep`, `.first`, `.unique`, `.squish`, `.repeated` and `.reduce(&[+])` compare and compute with what a `Proxy` element of an Array or a List fetches, not with the `Proxy` itself (#26106).
- `.first` on a List hands on the container the List holds, and `.grep` on an Array the one of a missing element, so a write to the result reaches it.
- A renamed named parameter such as `Int() :b($q)! is rw`, given a variable its coercion converts, holds the new value read-only and leaves the variable alone (#26092).
