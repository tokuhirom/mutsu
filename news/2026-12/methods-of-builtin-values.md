# Methods that `Any` and `Cool` give every built-in value

A `Uni`, a `Capture`, a `Stash` and `Nil` answer the list methods on their elements
(`"é".NFD.max`, `Foo.WHO.Set`, `Nil.end`), and an empty `Stash` is false. `(1..*).values`,
`.cache`, `.tree` and `.flat` stay lazy. `(1..4.5).reverse` steps down from `4.5`,
`7.5.FatRat.int` is `7`, and `NaN.chr` fails. `StrDistance`, `Slip` and `IO::Path` have the
numeric methods and `Version` of `Cool`; `is-whitespace`, `is-generic`, `serial` and
`Order` exist; and `5.can` says that an argument is missing.
