# Subs with a `*@r` and named parameters are called on the light path

`sub f(*@r, :$x)` ran the general binder on every call. A plain `*@r` next to
untyped named parameters is now filled by the light call path, whether or not
the call passes the names.
