# Methods that take copied named parameters run in compiled bodies to the end

A method such as `method transform(:$integrand is copy, :@points, :$axis = Whatever, *%args)`
used to leave the specializing tier early, or never entered it. These shapes now stay in the
compiled body:

- an `is copy` named parameter, and one whose default is a type object (`:$axis = Whatever`);
- `my %h = :$x`, `|%h<k>` in an argument list, and a type name in a scope that has a `use`;
- a nested call that passes named variables on to a method with the same kind of signature.
