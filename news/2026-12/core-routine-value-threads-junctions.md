# A core routine called through its code object autothreads

`&sqrt(any(4, 9))` was `NaN`, `&uc(any("a", "b"))` was `ANY(A, B)`,
`&chars(any("a", "bb"))` was `10` and `&abs(any(4, 9))` died with "Unknown
function: abs", although `sqrt(any(4, 9))` and `any(4, 9).&sqrt` threaded. The
same held for a routine in a variable or a hash, for `.map(&sqrt)`, `».&abs`
and a composition. Each of them now answers as rakudo does (#24227).

A call by name asks the autothreader and a call of a code object did not. Both
code-object call paths now decide with the same core signatures.

Those signatures were also misread in two ways, for calls by name as well. A
`+values` parameter takes a Junction whole, so `list(any(1, 2))` is
`(any(1, 2),)`; the same goes for `unique`, `repeated` and `squish`. A
`*%_` takes named arguments only, so `words(any("a b", "c"))` and `lines`
thread.
