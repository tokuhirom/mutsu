# Reading a routine as `&name` no longer builds a new value each time

`&helper` made a fresh code object on every read, which cost four times as much as the call it was
passed to. A routine that uses no variable from outside its body now keeps the object until routines
are redefined, wrapped or imported, so passing `&helper` to `.map`, storing it, or using it as the
default of a `&callback` parameter takes less than half the time it did.
