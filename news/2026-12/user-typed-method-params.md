# Method parameters typed with a class, role or enum bind on the fast paths

A method whose named parameter names a user type (`method m(K :$p)`,
`method m(Mode :$p = slow)`) went through the general binder on every call. The
fast and lean method frames now ask the method body's own type cache, so these
calls are planned like any other. Positional parameters typed with an enum or a
role, a subclass instance passed for a class, and enum values as arguments are
planned as well.
