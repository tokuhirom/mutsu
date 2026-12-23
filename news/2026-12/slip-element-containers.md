# `|@a` slips the array's own element containers

`for |@a { $_++ }` writes `@a`, and `(|@a, 5)` holds the containers of `@a`'s
elements, as in Rakudo (#23155). `>>++` and `>>--` step containers only: they
refuse a List, Range or Seq of bare values and reach the arrays inside a List.
