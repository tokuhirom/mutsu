# A grammar's rule is a regex code object however it is looked up

`G.^lookup('x')`, `.^find_method`, `.^methods`, `.can` and `.^method_table`
answered a stand-in for a grammar's `token`, `rule` or `regex`. It rendered as
a regex but did not match as one. They now answer the same code object that
`&x` is, so it works in a smartmatch, in `when`, `.subst`, `.comb`, `.match`
and `.grep`, and in a pattern (`<&rule>`). Two lookups of one rule are `===`,
and `.can` answers one object for each class that declares the rule (#24695).

`&sin.WHICH` and that of any other built-in routine no longer changes from one
call to the next.
