# `-M` modules are no statements of `$*CU`

`mutsu -MFoo` still loads and imports `Foo` as a written `use` would, but the
program's compile-time `$*CU` no longer lists that `use` among its statements,
matching rakudo, which loads `-M` modules outside the unit. A CHECK phaser that
rewrites `$*CU` still runs the program with the module imported (#21119).
