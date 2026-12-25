# A clone shares an empty `@.` or `%.` attribute that was already used

After `$x.a` was read once, or filled and emptied again, `$x.clone` had an `@.a`
of its own as long as the array was empty, so a `push` through one object did
not show in the other. As in Rakudo, the first use now makes the container, and
the clone shares it. The same holds for an attributive `BUILD(:@!a)` that was
given nothing (#24051).

A read of `@!a` inside a method does not count yet.
