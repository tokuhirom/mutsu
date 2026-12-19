# Calls into another module's subs take the light call path

A call to a sub that another compilation unit declares, whether qualified
(`Mod::f(...)`) or imported (`f(...)` after `use Mod`), always went through
the general binder. It also re-resolved the qualified name on every call.
Such calls now take the same light positional and named paths as a sub in
the same file, and a qualified name's resolution is cached the way a bare
name's is (except when the package has multi candidates under that name).

Measured with a positional sub, a sub with `@`/`%` and named arguments, and
an imported named sub: 9.5 µs → 1.1 µs, 6.7 µs → 2.4 µs and
5.8 µs → 2.5 µs per call.
