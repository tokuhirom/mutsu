# A class initializes its own attributes before those of its roles

`class C does A { has $.y = … }` ran the initializers of `A`'s attributes first.
As in Rakudo, the class's own now come first, then those of its roles, the role
named last first. `.raku`, `.gist` and `.^attributes` list them in that order.

A method that a class got from a role says so: `C.^find_method('m').package`,
`C.can('m')[0].package` and `&?ROUTINE.package` name the role (#23800).
