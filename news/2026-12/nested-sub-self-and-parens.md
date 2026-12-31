# Faster `f()` calls of a nested sub, and `self` inside one

Calling a sub declared inside a method or routine as `f()`, with parentheses,
now takes the same short path as calling it with arguments, and `self` in such
a sub or in a block is read without first asking whether a type or an enum
value has that name.
