# `mutsu -c` on a core module no longer panics in a debug build

Registering a package's `our proto` before the program runs now registers the
deferred routines of the same name first (#24104).
