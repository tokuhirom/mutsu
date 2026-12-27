# An `EVAL` sees the labels around it

A loop label is a lexical whose name is a term for its `Label` object. mutsu's
parser knew the labels of a unit and read their names as constants, so an
`EVAL`, a unit of its own, refused them:

```raku
L: for 1 { say EVAL 'L.name' }    # Undeclared routine: L
```

A scope whose code calls `EVAL` (or looks a name up with `::('L')`) now declares
the names of its labels. Other scopes are compiled as before.
