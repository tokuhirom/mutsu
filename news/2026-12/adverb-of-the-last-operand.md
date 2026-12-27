# An adverb belongs to the operator before the subscript

An adverb binds at the precedence of item assignment, to the loosest operator before it that is tighter than that. mutsu gave it to the subscript it touches, so `True && %h<a>:exists` ran where Rakudo refuses it. It now says `You can't adverb &infix:<&&>`, also for the other short-circuiting operators, `xx`, the comparisons, `~~` and `(elem)`.

An operator that is a routine is called with the adverb: `1 + @a[0]:exists` finds no candidate of `infix:<+>`, and a declared `infix:<foo>` with a parameter `:$exists` receives it. `$c ?? 1 !! %h<a>:exists` and `$c ?? %h<a>:exists !! 1` are refused as well. Put the subscript in parentheses, `1 + (@a[0]:exists)`, to ask it instead.

`%h<a>:exists && 1`, `so %h<a>:exists`, `1, %h<a>:exists` and `$x = %h<a>:exists` work as before.
