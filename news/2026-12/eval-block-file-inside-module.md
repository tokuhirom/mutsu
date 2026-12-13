# EVAL code inside a module reports its own file

A routine or block compiled by an `EVAL` that runs inside a module now reports the EVAL's file bare
(`EVAL_0`, or the `:filename` given) as its `.file`, as rakudo does, instead of appending the
module's name (`EVAL_0 (Foo)`). BDD::Behave's in-process spec discovery, which keys its registry by
`&block.file`, now finds the specs it loads (#21836).
