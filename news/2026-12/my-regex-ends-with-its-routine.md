# A `my regex` in a routine no longer replaces the outer one

After a sub, a method, a closure or a loop body that declares `my regex g` (or
`my token` / `my rule`) had run once, `&g` and `<g>` of the code around it used
that regex instead of their own. The declaration now ends with its scope, as a
`sub` does (#24241).

A regex literal or a closure made in the scope keeps the regexes it calls:
`{ my regex g { a }; $r = /<g>/ }` died with "No such method 'g'" when `$r` was
matched after the block.
