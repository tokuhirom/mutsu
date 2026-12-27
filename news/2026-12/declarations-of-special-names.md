# Declarations of `@_`, `@!` and `$.a`

- A routine or a block whose only use of `@_` is `my @_` takes arguments: `sub f { my @_ }; f(1, 2)` was refused. `state @_`, and `state $x` beside a parameter `$x`, no longer hide the parameter.
- `array[int].new(<3>)` stores an `Int`, not an `IntStr`. An `array[int]` refuses a range that is not one of integers with Rakudo's message.
- `sub f(@!, @!) { }` and `my ($a, &/, &/)` are redeclarations, and `my ($a, &!) = 1, 2` checks the type. `my @!;` and `my &!;` name what is wrong.
- `my $.a` outside a class is a worry of the compiler, not a warning when the line runs.
- The errors about a redeclared constant and about a name already bound to an outer symbol point at the declaration.
