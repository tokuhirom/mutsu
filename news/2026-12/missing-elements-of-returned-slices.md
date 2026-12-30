# Missing elements of a returned slice are read again

- `sub f { %h<a c> }` hands out the containers of the elements since #25672. Where `%h<c>` does not exist, `f()».defined` answered `True` for it, and `[+] f()`, `[max] f()`, `f().sum`, `max f()`, `.reduce(&max)` and `f()».succ` did not see the default of the hash. They read the element now, for arrays and for closures too.
- So do `.map(*.defined)`, `.grep`, `.first`, `Z//`, `X//`, `Z=>`, `cross(:with)` and `g(|f())` with a typed parameter, a `where` clause or several candidates.
- `(f(), f())».++` over such slices creates the missing elements.
