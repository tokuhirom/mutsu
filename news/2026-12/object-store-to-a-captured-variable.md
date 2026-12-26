# Assigning an object to a captured variable is as cheap as assigning a number

`$f = Field.new` in a nested sub or a closure, where `$f` belongs to the
enclosing routine, now writes through the variable's container directly. Only
numbers, strings and type objects did. The same goes for a typed variable
(`my Field $f`) given a value of exactly its type, and for `@!x = ...` used as
an expression (`$done and @!x = @y`). (Refs #23855)
