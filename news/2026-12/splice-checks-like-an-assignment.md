# `.splice` checks inserted values as an assignment does

A wrong-typed value given to `Array.splice` now fails with
`X::TypeCheck::Assignment` and the message an element assignment has, as in
Rakudo 2026.12, which no longer throws `X::TypeCheck::Splice` (#23480). The
values go through the same check as `push`, so an array with a coercion type
(`my Int(Str) @a`) coerces them too.

The order of the checks follows Rakudo as well: offset and size first, then a
lazy list, then the values. Among several values a lazy list is one element.

A native array unboxes what is spliced in. `@i.splice(0, 0, "x")` reports "This
type cannot unbox to a native integer", an `Int` that does not fit is refused
instead of stored, `my int8 @b` wraps, and a `Bool` or an allomorph is stored
as its plain integer.
