# `R` operators after a comma

A reversed operator now keeps the precedence of the operator under it inside a comma list: `[1, 2 R- 5, 3]` is `[1, 3, 3]`, and `say "c", 1 R~ 2` prints `c21`. Before, the whole list to the left of the operator became its left operand. A reversed list infix (`RZ`, `RX`, `RZ+`) is still looser than the comma, and now takes the comma list on its right as well ([#23345](https://github.com/tokuhirom/mutsu/issues/23345)).
