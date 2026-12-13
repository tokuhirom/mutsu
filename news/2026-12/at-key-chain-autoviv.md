# `.AT-KEY` on a missing key vivifies through chains and raw bindings

`%h.AT-KEY('a').AT-KEY('b') = 1` died with "cannot assign through .AT-KEY on
non-instance", and a routine that walks a hash by calling `SELF.AT-KEY(k)` on
a sigilless parameter (`\SELF`) lost the write: the second level read the
missing first level as a plain `Any`. Rakudo's `Any.AT-KEY` on an undefined
container answers a container that creates the whole path on its first write.

The missing element's deferred token is now extended by one key step when
`.AT-KEY` is called on it, also when the token sits in a sigilless binding. A
`List` of such element containers returned by an `is raw` routine assigns
through them (`List.STORE`), and an object hash's missing key is assignable
through `.AT-KEY` as well. Rakudo::Slippy::Semilist's `%h{||@path} = v` relies
on all of these (#21875).
