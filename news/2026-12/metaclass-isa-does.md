# `.^isa(T)` and `.^does(R)` remember their answers

Asking an object's metaclass whether it is of a type or does a role walked the
whole method lookup each time. The answer is now kept per class and type, as
it already was for `.isa` and `.does`, until a class or role changes.
