# `Foo:D` of a module's constant is the type the constant holds

With `my constant Foo = Str` in a module and a `class Foo` in the program,
`$x ~~ Foo:D` in the module tested against the program's class, at once or after
the program had asked the same question. It now tests against `Str:D`.
