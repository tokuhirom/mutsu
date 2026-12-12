# A primed multi method no longer runs its call in rw context

`my &h = C.^lookup('m').assuming($obj); h(...)` primes a multi method's
dispatcher with its invocant. The dispatcher lists its candidates' callables,
and the `&h(...)` call asks whether any of them returns a container. A
method's callable is compiled as a method body, not a `Routine`, so the block
heuristics answered "container". The whole call then ran under
`rw_return_context`, every nested call included. A bare type name read
inside it answered its env cell instead of the type object, `self` in a nested
method was that cell, and `self.CREATE` in a user `.new` failed with
"No such method 'CREATE'".

A method's callable now answers from its own declaration (`is rw`, `is raw`,
`return-rw`).

`Math::DistanceFunctions` resolves its distance functions this way
(`self.^lookup($name).assuming(self)`). Every native distance call in
`ML::Clustering`'s `find-clusters` used to die inside
`NativeHelpers::Array`'s `copy-to-carray` and fall back to the pure-Raku
implementation, printing "Could not use native implementation." 25,000 times
per k-means step (#21074).
