# `mutsu -c` runs nothing but the compile-time phasers

A syntax check called `MAIN`, ran the `LEAVE`, `KEEP` and `UNDO` phasers of the
program, and the bodies of its modules and classes, so checking a script could
write files or fail where the script is fine. `-c` now runs BEGIN and CHECK
phasers only, as Rakudo does, those CHECKs that stand in a block or a module's
sub included.
