# A program-scope routine called through its code object (`&work`) calls a
# program-scope sibling by name (#19928). Prints each result; the caller
# compares them and reads the `MUTSU_VM_STATS` kernel lines.
sub inc($x) { $x + 1 }
sub work { my $s = 0; for ^20_000 { $s = inc($s) }; $s }

my &w = &work;
say 'code-object=', w();
say 'direct=', work();
say 'thread=', await start { w() };
