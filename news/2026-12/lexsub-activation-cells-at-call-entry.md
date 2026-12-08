# Named lexical subs bind free-variable cells at call entry

Compiled free-variable reads in a sub declared inside a routine now take the
cell of the declaring activation selected when the sub is called. A sibling or
recursive call inherits the live declaration's cells; an escaped call uses the
latest cells recorded by the declaration. The compiled read no longer walks
the caller's environment chain to find a hidden alias on its first access.

The named, fast, both light, and code-value call paths use the same binding.
A code value's captured alias overrides a newer declaration of the same sub.
When a closure calls a named sub, its captured alias is selected at call entry.
An alias also distinguishes a nested declaration from a program-scope routine
that shares identical compiled bytecode.
The declaration's compiled body identifies its cells independently of other
subs with the same name. Recursion and caller shadowing are covered by
`t/routines/lexical-sub-static-link-activation.t`.
