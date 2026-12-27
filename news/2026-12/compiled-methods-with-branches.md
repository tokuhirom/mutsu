# More methods with branches stay compiled

Two shapes used to send a method back to the interpreter on every call:

- `my $x` of the same name in two branches (`if … { my $k = … } else { my $k = … }`);
- a `with` whose condition is false.

Both now run as compiled code.
