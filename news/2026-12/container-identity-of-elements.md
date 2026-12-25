# `=:=` sees the container of an element

After `my \c := @g[1]`, `c =:= @g[1]` was False: an element was only compared as a container with a `$`
variable of the same block. Both operands now give the container they denote, so the answer is True for a
sigilless name, a raw parameter, a loop variable, a name that a closure reads from outside, a nested or
multi-dimensional subscript, `$array[1]` and `.AT-POS(1)`, whichever name of the array the subscript
goes through (#24058). Two reads of an element that does not exist (`@g[5] =:= @g[5]`) are different
containers, as in Rakudo.
