# A routine declared as `take` shadows the builtin's `&take`

`&take` always resolved to the builtin's callable form, even inside a block that
declares its own `take`. A lexical `my proto sub take(|) {*}` with its candidates
therefore answered the builtin's signature, `:($arg0)`, instead of the proto's
`:(|)`. Resolution now hands out that form only when the program declares no
routine of the name, as for any builtin. `&take` without a declaration is
unchanged. `return` has the same shortcut and gets the same rule.
