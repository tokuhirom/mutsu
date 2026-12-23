# Closures and `.map`/`.grep` blocks run specialized

The specializing tier compiled methods and subs; a pointy block, a WhateverCode or a placeholder block always ran op by op. A closure whose body works on its parameters, its own `my` scalars and what it captured now gets a compiled body too, shared by every closure made at the same place, with the captured variables read from the closure being called.

The blocks of `.map` and `.grep` take the same path: an element is passed as an argument instead of being bound into the surrounding scope by name. A body the tier cannot finish continues in the ordinary frame from where it stopped.

A closure that captures a variable nothing reassigns also takes the light call now; before, only a reassigned one did.
