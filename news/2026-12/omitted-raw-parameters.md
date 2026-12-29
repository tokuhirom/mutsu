# An omitted `is raw` parameter is read-only, and binds on the fast method path

Assigning to an omitted `is raw` parameter (`method m(:$t is raw) { $t = 5 }`)
stored into nothing; it now fails as in Rakudo, also when the default is a
literal. A method called without its optional `:$x is raw` argument no longer
falls back to the general binder.
