# A Seq-bound `@` parameter stored in an array renders without `$`

`sub g(@c) { my @y; @y.push: @c; say @y.raku }; g((1,).Seq)` printed
`[$(1,),]`; rakudo prints `[(1,),]`. An `@` parameter bound to a Seq holds a
Seq-backed List, and its element-store itemization (`SeqView::ItemList`) was
rendered with the sigil, while a stored List renders bare. The element
renderer now treats it like a List (#22902).
