# A parse-time BEGIN sees an array's .VAR.name as its variable's name

Inside a parse-time `BEGIN` or a `will begin`, an array's or a hash's
`.VAR.name` was `element`, the name of an anonymous container. The run's
`my @x` names its fresh container `@x`, but the parse-time container the
loader binds for the `BEGIN`'s run had no name.

The loader now stamps the variable's name on the aggregate it binds, unless
a declaration already named it (`name_pad_aggregate`). `my @z will begin {
say $_.VAR.name }` prints `@z`, as on rakudo (#20883).
