# The error of an unknown trait lists what is expected, and `also is` stays in the routine's body

`sub f is nosuch { }` now ends its report with the traits that rakudo lists
under "expecting any of", for a routine, an attribute and a parameter, and the
exception has them as `.highexpect`. Every trait that `NativeCall`, `Test` or
`experimental` brings gets the "Did you forget 'use …'?" line, on whatever it
is written. The report points at the name behind `multi`, `proto` and `token`
too, and at the `also is nosuch` statement itself when the trait is written in
the body.

`also is rw` in a routine is a `RakuAST::Statement::Also` of its body in
`.AST`, in its place, and no trait of the header; `.DEPARSE` and `.EVAL` of such
a tree work (#23411).
