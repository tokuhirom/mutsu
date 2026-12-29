# Short subs with a class- or role-typed parameter are called faster

`sub f(Positional $x) { $x }` was sent through the general parameter binder on
every call, because the first call never recorded what the later ones needed.
