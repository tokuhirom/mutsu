# Passing `&f` in the scope that declares `sub f` no longer rebuilds the sub

Reading `&f` in the very scope that declares `sub f` (`cas $x, &f`,
`.map(&f)` at the top level of a program) built a new code object each time.
A sub that names no variable outside itself now keeps the first one, as reads
from inside other routines already did.
