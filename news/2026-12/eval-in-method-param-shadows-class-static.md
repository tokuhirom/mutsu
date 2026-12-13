# An `EVAL` in a method reads the method's parameter, not a same-named class-body `my`

`class B { my $pos = 'static'; method m($pos) { EVAL '$pos' } }; B.new.m(2)`
answered `static` instead of `2`. The same happened to a method's own `my`
and to a package sub's parameter that shared a name with a package-body `my`.
The `EVAL`'d unit now knows which names the routines around the call declare,
so their bindings shadow the class or package store, as they do in the
routine's own code (#21673).
