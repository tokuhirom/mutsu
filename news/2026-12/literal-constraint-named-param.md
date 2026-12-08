# A literal before a parameter constrains it (`'multi' :$m!`)

A literal written before a parameter -- `'multi' :$multiness!` in
Traced::Routine, `42 :$n`, `'a' $x` -- is that parameter's value constraint
in rakudo: the argument is smartmatched against the literal. mutsu read a
literal only as a whole anonymous literal parameter, so the signature failed
to parse. The literal is now the following parameter's post-constraint
(combined with an existing `where` through `all(...)`) (#20466), and
Traced::Routine loads as on rakudo.
