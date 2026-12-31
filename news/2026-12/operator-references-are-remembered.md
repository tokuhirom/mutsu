# A reference to a built-in operator is looked up once

`&[cmp]`, `&infix:<+>` and the other references to built-in operators searched
every place a user could have declared such an operator, each time they were
read. That made a parameter default such as `:&cmp = &[cmp]` cost several times
the call it belonged to. The answer is now kept until a routine is declared,
as it already was for `&name` of a user's own sub.
