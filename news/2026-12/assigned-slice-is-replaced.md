# A variable that holds a slice a block answered can be assigned again

`my &f = { @c[0, 1] }; my $r = f(); $r = "new"` wrote through to `@c`. The slice
is now replaced in the container of `$r`, and only `my $r := f()` binds the
elements of the array.
