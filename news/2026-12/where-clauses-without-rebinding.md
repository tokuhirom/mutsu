# A `where` clause is asked without binding the parameter again

A `where` clause that ran code (`where .chars > 2`, `where { $_.defined }`) had
its parameter bound under its name, and given back, around every check, and a
block's syntax tree was walked twice per check for placeholders (`$^n`). The
compiler now records both facts with the clause: the parameter is bound for the
check only when the clause may name it, and the tree is not walked at run time.

The five copies of the check (positional, named, slurpy and capture parameters)
are one (`where_clause_holds`).
