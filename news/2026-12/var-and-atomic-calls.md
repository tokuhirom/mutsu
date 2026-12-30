# `$x.VAR` and the atomic operators are called more directly

`$x.VAR` on a variable holding a plain scalar no longer asks what a method that
changes its receiver needs to know (#15829), and `$v⚛++`, `⚛=` and `cas` skip
the search for a routine of that name (#12120).
