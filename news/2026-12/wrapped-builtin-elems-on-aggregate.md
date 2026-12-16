# A wrapped built-in `elems` runs for `@` locals

`Array.^find_method('elems').wrap(...)` now runs its wrapper for
`@a.elems` and for an itemized Array (`$x = @a; $x.elems`), as Rakudo does.
Before, the `.elems` fast path answered from the array and skipped the
wrapper (#22385).
