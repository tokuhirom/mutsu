# A role's parameter is nearer than an outer variable of its name

`my @x = 5; role R[@x] { method m { @x } }` read the outer `@x`: the members
of a role got an `@x` or `%x` parameter without its sigil only. A statement of
the role's body and the initial value of an attribute (`has $.a = $x`) read the
outer variable even for a scalar. All of them read the parameter now, also in
a closure and when the role is mixed in with `but`.
