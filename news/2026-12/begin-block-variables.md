# A variable declared in a `BEGIN { }` block ends with the block

`BEGIN { my $x = 3 }; say $x` printed 3. The block runs while the program is
parsed, and its variables stayed in the environment that the check for
undeclared variables asks. They are taken away after the run now, so `$x` is
"not declared" there, as in rakudo (#25432). A `my $*x` of the block is gone
after it as well. The statement form, `BEGIN my $x = 3`, still declares in the
scope around it.
