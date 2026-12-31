# `(temp @a[$i++]) = 7` computes the subscript once

An assignment, a compound assignment, `++` and `.=` to a parenthesized `temp` or `let` computed the subscripts of an element, or the object of an accessor, a second time, and so changed another element than the one saved. `(temp @a[$i++]) = 7`, `temp @a[$i++] += 7` and `(temp f().x) .= succ` now compute them once, and `(temp @a[$i++])++`, `(temp f().x)++` and `temp f().x += 5`, which died, work.

A block given to `.map` that reads a sub, and then declares an enum with a key of that name, no longer dies with "Too few positionals passed".
