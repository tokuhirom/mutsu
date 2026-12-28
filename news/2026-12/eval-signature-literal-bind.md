# A signature literal in an `EVAL` binds the variables around it

`my $a = 1; EVAL q[:($a) := \(4)]; say $a` prints 4, as in Rakudo; it was
refused before (#25196). The variables a signature literal binds are readonly
unless their parameter is `is rw`, `is raw` or `is copy`, and those of a nested
signature are bound too: `:([$a, $b]) := \([1, 2])`.
