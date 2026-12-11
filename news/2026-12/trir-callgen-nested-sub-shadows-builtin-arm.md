# A TRIR call to a nested sub named `emit` reaches the sub

A routine-nested `sub emit`, `sub first` or `sub take` called from a routine
that runs on the typed IR (TRIR) now reaches the sub, as it does on the
bytecode path. TRIR's generic call site checked for a shadowing user routine
only when the name was on `BUILTIN_FUNCTION_NAMES`. The built-in funnel also
answers names that are not on that list (`emit`, `first`, `take`, `head`,
`split`, ...), so for them the TRIR call reached the core routine. `emit`
died with "emit without supply or react". The check now covers every name a
builtin arm answers, less the core type coercers (#21045).
