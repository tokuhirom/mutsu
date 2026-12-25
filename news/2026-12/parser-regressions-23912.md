# Forms that had stopped parsing parse again

A signature literal on the left of `:=` in a tool that only parses, the
precedence traits on an operator whose name holds a `:` (`infix:<::>`,
`postfix:<:x>`), `is rw` on an optional variable of a declaration
(`my ($x? is rw) = 1`), an empty or numeric `q:v` quote in a tool that only
parses, a method call after `{ ... }\` (also on the next line), and
`has $.x is default(constant X = 1)`. A stray character after a heredoc marker
is reported and no longer panics (#23912).
