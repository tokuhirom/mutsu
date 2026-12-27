# A name that a `use` installs cannot be declared again

`use Test; class Test { }`, or a class with the name of a type that a used
module declares or exports, is now "Redeclaration of symbol", as in rakudo. A
nested block can still declare its own: a class with the name of a module's
role is no longer refused there. `Test.^name` after `use Test` works.
