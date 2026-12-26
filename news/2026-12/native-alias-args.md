# A native value read through an alias picks the native multi candidate

With `multi b(int)` and `multi b(Int)`, `@n.map({ b($_) })` over a `my int @n`
called the `Int` one, and so did a name bound to a native variable, a sigilless
name and the topic of `for` and `given`. They are native arguments now (#23866).
