# `.map`, `.grep`, `.first` and `for` over a shared hash no longer crash

Iterating a hash that other threads insert into (a `has %!h` written from `start` blocks) with `.map`, `.grep`, `.first` or `for` could crash the interpreter with a segmentation fault, a huge allocation, or "capacity overflow". It happened in a few runs out of a hundred, and showed up as an intermittent CI failure. The walk that builds each element's container now holds the hash's lock, the same one its writers take.
