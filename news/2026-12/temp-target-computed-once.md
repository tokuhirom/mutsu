# `temp @a[$i++] += 7` computes the subscript once

A compound assignment or `.=` after `temp` or `let` without parentheses computed the subscripts of an element, or the object of an accessor, a second time, and so changed another element than the one saved. `temp @a[$i++] += 7`, `temp @a[$i++] .= succ` and `((temp @a[$i++]), my $y) = 8, 9` now compute them once, `(temp $x) .= uc` changes the variable, and `temp f().x += 5`, which died, works.

A block given to `.map` that reads a sub, and then declares an enum with a key of that name, no longer dies with "Too few positionals passed".
