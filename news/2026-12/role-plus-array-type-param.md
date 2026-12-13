# `role R[+@set]` takes several arguments

`role R[+@set] { ... }; R[1, 2, 3]` died with "No matching candidate found
for the parametric role" (#21740). The candidate arity check let only a `*@`
slurpy take extra arguments; a `+@` one-arg-rule parameter is not marked
slurpy, so three arguments were too many for its one parameter.

The check now treats `+@` (and a sigilless `+name`) like `*@`.
ProblemSolver's `ProblemSolver::Domain[1, 2, 3]` instantiates.
