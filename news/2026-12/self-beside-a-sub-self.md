# `self` is the invocant beside a `sub self`

A class, a role or a file that declares a `sub self` (or a `my &self`) no longer
turns the `self` of its methods into a call of it. `self()`, with parentheses,
still calls the sub, and `self` outside of a class is refused at compile time
(#25796).
