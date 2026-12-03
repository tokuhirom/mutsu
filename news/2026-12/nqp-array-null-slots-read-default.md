# An Array reads its nqp null slots as its default

An `nqp::bindpos` past the end of an Array's storage, or an `nqp::setelems`
that grows it, leaves null slots. Rakudo's Array reads such a slot as its
default: `Any`, the element type object of a typed array, or its
`is default(...)` value. mutsu answered the raw `Mu` placeholder the slot
holds (or, after `setelems`, `Nil`) through `[i]`, `.raku`, `.gist`, `for`
and `.map`.

The slots are now holes holding the `Mu` marker whatever list `setelems`
grows, and every Array read path -- the element read and its fast lane, the
whole-array views, the live `for` and `.map` sources, and the element cell a
`for` aliases -- reads such a hole as the Array's default. A `List` over an
`IterationBuffer` still reads it as `Mu`, and an Array assigned from such a
List stores those `Mu` values as elements (#20085).
