# A `.wrap` slows only the routine it wraps

One `.wrap` anywhere in a program used to turn off compiled bodies, loop
kernels and call-site caches for every call until the program ended. A call
now asks about the routine it is about to run: a sub call by the names that
were ever wrapped, a method call by the methods its receiver's class can
reach. Only a wrap of an operator, `max` or `min` still turns compiled bodies
off, because they compute those in place (ADR-23783 D2).

| ns per operation | no wrap | another routine wrapped, before | after |
|---|---|---|---|
| sub call | 79 | 603 | 80 |
| sub call in a hot loop | 5 | 429 | 5 |
| recursion, 5 levels | 81 | 1,722 | 81 |
| method call | 261 | 1,403 | 254 |
| role method call | 100 | 806 | 97 |
| `abs($i)` | 249 | 1,554 | 250 |

A wrap of a method with the same name in an unrelated class no longer matters
either: an accessor read went from 24 to 435 ns, and now stays at 24 (#23783).
