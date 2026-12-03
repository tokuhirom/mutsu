# A parametric role's type capture stays the role's

Composing `role P[::T]` as `P[Int]` binds `T` for the role body. That
binding used to be left behind in the scope that composed the role. After
`P[Int].new`, `::('T')` there answered `Int`. A later `role T` whose method
carried a wrapping trait then resolved `T` as `Int`, and `T.new.mt` died with
"No such method 'mt' for invocant of type 'Int'". The composition now puts back
what that scope held under the capture's name once the role body has run.
#19980.

The role body's own subs had read `T` only through that leftover binding. A
role body statement that registration or composition runs on its own now
compiles as part of a role body. A `sub` it declares has the role body, not
the program scope, as its lexical outer, as a role method does, so it reads
`T` through the frames that call it. A role's methods bind its type
parameters with their capture markers. A sub of `P[::T]` called from a
`P[Int]` method now sees `Int` even after a `P[Str]` was composed. Before,
it saw whichever parameterization was composed last.
