# `@a` names the placeholder parameter `@^a`

`{ @^a; @a.elems }` is `-> @a { @a.elems }`. The plain name of a placeholder
written `@^a`, `%^h`, `&^f`, `$:n` or `@:n` was undeclared in mutsu, in the block
itself and in the blocks below it; only `$^a` worked. It names the parameter
everywhere now, also in a named routine, a string, a regex, an `EVAL` or a
`start` block (#24085). `&^f;` as a statement of its own no longer draws the
"Useless use" worry.
