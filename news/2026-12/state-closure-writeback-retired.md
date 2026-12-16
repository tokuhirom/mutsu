# A closure call no longer copies captured `state` variables back at its exit

`StateVarInit` recorded a `__mutsu_state_key::<name>` entry for every `state`
variable, and every closure call in a program that had one probed that key for
each of its free variables at its exit, copying a captured state variable's value
back into the state store. A `state` variable has lived in a cell shared by its
slot, the env and the state store since 2026-08, so the closure's write already
reached the store through the cell and the copy-back was redundant.

The entry is now written only for a state variable kept as a plain value (a native
buffer type such as `state buf8 $b`), so a program whose state variables are all
celled never arms the closure exit's metadata pass. A two-variable closure call in
a program with a `state` variable went from 20,502 to 19,503 instructions (-4.9%,
callgrind slope), the same as in a program without one (#22366).
