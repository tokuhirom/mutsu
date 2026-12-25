# Two roles of one class keep their variables apart

`role R { my $v = 1; ... }` and `role S { my $v = 5; ... }`, composed into one
class, shared one `$v`: the methods of both read and changed the same variable.
So did a role and the class that does it, or a role and the role it does. Each
body now has its own variables, arrays, hashes and constants, also in the
default of an attribute, in `BUILD` and `TWEAK`, in a closure and in an `EVAL`
of the methods.
