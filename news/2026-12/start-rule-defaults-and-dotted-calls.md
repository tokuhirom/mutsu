# A start rule takes its defaults, and `<.name>` is a method call

`grammar G { token TOP(:$x = 1) { a ** {$x} } }; G.parse("a")` left `$x`
undefined; the parameters of the start rule are now bound as those of a called
rule are. `:$x` in the arguments of a rule passes the value on instead of a
bare number.

`<.name>`, `<alias=.name>` and the items of a character class (`<+name>`,
`<-name>`) are method calls on the cursor, so they no longer find a lexical
`my token name`. An unknown name in a class dies with `X::Method::NotFound`
each time it is called. It died only the first time and then matched nothing.
