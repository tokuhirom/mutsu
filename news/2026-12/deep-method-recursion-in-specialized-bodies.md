# Deep method recursion through specialized bodies no longer crashes

A method that recursed through a planned call or a specialized body ran
natively with no frame entry in between, so it never checked the remaining
native stack. Deep recursion (`self.f($n - 1)` a hundred thousand levels
down) killed the process with SIGSEGV. The planned-call replay now checks
the stack headroom like every other call entry, and grows the stack or
raises the catchable "Too deep recursion" error.
