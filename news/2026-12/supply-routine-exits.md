# `return` and `fail` in a supply leave the routine around it

- `sub f { supply { return 3 }.list; 5 }` answers 3, as in Rakudo, and a `fail` there answers the `Failure`.
  Before, the supply quit with it or `.list` threw. The same goes for `.tap`, `await`, a `whenever`, its
  `LAST` and `QUIT` phasers, and the blocks of `.map` and `.grep`.
- When the routine has ended before the tap, the supply quits: a `return` with an `X::ControlFlow::Return`.
