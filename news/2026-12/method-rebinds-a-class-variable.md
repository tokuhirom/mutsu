# A method can bind a variable of its class to another variable

`class C { my $x := 3; method r { my $n = 5; $x := $n } }`: after `C.r`, the
class's `$x` is `$n`'s container. Another method could not assign to it ("Cannot
assign to an immutable value"), and a later change of `$n` was not seen. The same
for a variable of a module that a sub binds.
