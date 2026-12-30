# Method objects answer what subs answer about themselves

A method object (`.^find_method`, `.^lookup`, `.^methods`) has
`is-implementation-detail`, `prec`, `precedence`, `associative`, `soft`,
`onlystar` and the others that a sub has; they were "No such method". `is
implementation-detail` can be read back from methods, protos and multi
candidates, and `.cando` of an `.assuming` routine matches the arguments that
are left.
