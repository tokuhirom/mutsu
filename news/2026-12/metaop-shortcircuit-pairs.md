# `X||` and `Z&&` make one result per pair

`(1, 0) X|| (3, 4)` is `(1, 1, 3, 4)`, where it was `(1, 3, 4)`: a left element that decides the result now makes one result per right element. The result is a `Seq`, `andthen` drops an undefined left element, and a right operand that is not a parenthesized list runs once ([#23352](https://github.com/tokuhirom/mutsu/issues/23352)).
