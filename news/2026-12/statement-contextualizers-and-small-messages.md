# `@(1; 2)` is the value of its last statement, and clearer messages

- The parentheses of `@(...)` and `%(...)` hold statements as those of `$(...)` do: `@(1; 2)` is `(2,)`, not `(1, 2)`, and `$(;1)` is `1`. `.AST` keeps an empty statement (`$(;)`) as `RakuAST::Statement::Empty`.
- `push`, `append`, `unshift` and `prepend` on a defined object that has no such method (`push @a, 1 ... 3`) fail with the "Cannot resolve caller push(Seq:D: )" message of Rakudo.
- `gather { take 1, 2 and 3 }` warns about the useless `3`, and the warning for the operand of `and`, `or`, `&&` and the like points at it.
- `$DISTRO` or `$FOO` beside a class `Foo` suggests the type. `@Foo` with only a class `Foo` in scope is an undeclared variable.
- `=table` followed by `=row` says "=row outside of table".
