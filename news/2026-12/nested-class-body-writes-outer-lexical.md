# A nested class body writes the program's lexicals, not a package variable

A statement in a class body nested in another class body compiled the
program's `my @n` as a package variable of the inner class: its statement
chunk did not know the names the outer body's chunk resolves as lexicals. So
`my @n; class A { class N { @n = 1, 2 } }` left `@n` empty, and so did the
replay of a parse-time `BEGIN` there (`BEGIN @n.push: 1`). A scalar worked by
accident, through the bare-name fallback. The inner chunk now inherits the
outer chunk's lexical names, the same rule a class body at the top level
already followed (#11086).

Closes #21002. Filed #21008 (a role in a `package` or `module` body) and
#21009 (an outer class's `our` array) for the cases this does not cover.
