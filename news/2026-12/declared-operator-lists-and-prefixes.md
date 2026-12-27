# Declared operators around the comma, `X` and the prefixes

An infix declared looser than `X`, `Z` or `...` now has their whole result as
its operand, and one declared between them and the comma has the comma list:
with `sub infix:<xy>($a, $b) is looser(&infix:<X>)`, `(1, 2 X 3 xy 4)` is
`((1, 2) X 3) xy 4`, where only the last element of the list was crossed before.

A prefix declared looser than the comma takes the list after it (`neg 1, 2`),
except in the initializer of a scalar and in the value of `name => ...`, which
end at the comma. An infix declared next to a prefix or a postfix
(`is tighter(&prefix:<->)`) is read at all: it was a "Two terms in a row".

The routines of derived operators work for a declared operator too:
`&prefix:<[xy]>`, `&prefix:<[\xy]>`, `&infix:<Zxy>`, `&infix:<Xxy>` and `[Rxy]`.
`is tighter(&f)` and `is looser(&f)` of a routine that is no operator are errors
when compiled.
