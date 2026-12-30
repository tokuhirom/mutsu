# A `my $*CWD` in a loop body is not the `$*CWD` of an `indir` in a thread

`for ... { my $*CWD = 'x'; await start indir $dir, { $*CWD = 'y' } }` changed the
loop's variable, and the block read it instead of the directory. A closure made
in a loop body no longer puts the dynamic variables of its iteration over those
of the scope it is called from.
