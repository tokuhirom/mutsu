# `&WHAT`, `&DEFINITE` and the other MOP macros are compiled `Sub`s

ADR-20164, which the maintainer accepted on #20209, makes a setting routine
whose rakudo body is a method call a real `Sub`. The first time a program needs
it, mutsu compiles the routine from rakudo's own declaration, for example
`sub DEFINITE(Mu \x) { x.DEFINITE }`. The `Sub` is kept for the interpreter's
life.

```raku
say &DEFINITE.signature;           # (Mu \x)
say (1, Int).map(&DEFINITE);       # (True False)
say CORE::<&REPR>(1);              # P6opaque
```

All seven MOP macros (`WHAT`, `HOW`, `WHO`, `WHICH`, `WHERE`, `DEFINITE`,
`REPR`) work this way:

- Reading `&NAME` gives the compiled `Sub`.
- A by-name handle, such as `CORE::<&DEFINITE>` or `::('&WHO')`, runs the
  same `Sub`, and so does any method asked of the handle.
- `&WHAT` and `&HOW` used to call the method through the interpreter's
  run-time dispatcher. That path is gone.
- `CORE::` now lists all seven.
- A direct `NAME(x)` call still compiles to `x.NAME` and needs no `Sub`.
