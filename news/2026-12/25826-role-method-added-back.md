# A role's method added back by a metaclass keeps the role's scope

`A.^add_method('m', A.^find_method('nm'))`, with `nm` from a role that `A`
composes, still reads the variables of the role's body when the class declares
some of the same name. So a role method in a `monitor` (OO::Monitors) reads the
parameter of its role, not the monitor's variable (#25826).
