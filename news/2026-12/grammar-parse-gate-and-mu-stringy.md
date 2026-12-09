# Grammar's parse methods are found through the method table; `Mu.Stringy` is a row

The method dispatcher no longer matches `parse`, `subparse` and `parsefile` by
name: it asks the method table whether `Grammar` declares the method, and the
row's handler now reads a `Proxy` argument itself. `Mu.Stringy` became a base
row that asks the receiver's own `Str`, as Rakudo's does, so
`$obj.Mu::Stringy` of a class with a `Str` method now answers that method's
string instead of the default `Class<id>` rendering (ADR-11276 §9.222).
