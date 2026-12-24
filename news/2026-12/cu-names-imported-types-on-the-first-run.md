# `$*CU` names an imported type on the first run too

A `CHECK` phaser that reads `$*CU` saw a type of a used module as a routine
call when a module was parsed rather than read from the precompilation cache.
A parse of a module that starts while the program is being compiled no longer
clears the names the program's own parse knew (#23660).
