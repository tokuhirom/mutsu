# A bare block refuses a second argument

`my &n = { 42 }; n(1, 2)` dies with "Too many positionals passed; expected 0 or
1 arguments but got 2", as in rakudo (#24111). So does a block handed to
`.reduce`. The extra arguments used to be dropped. A block that reads `@_`
still takes them all.
