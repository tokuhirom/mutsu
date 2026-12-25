# Undeclared attributes and unknown parents stop the compilation

`class A { method m { $!nope } }`, `class A is Nope { }`, `role R does Nope { }`
and `class A { trusts B }` are errors before the program runs, as in Rakudo,
also when the class stands in a block that is never entered. They used to be
reported when the class was declared, after earlier statements had run.

Several of them were not reported at all: `$!x` where only `@!x` is declared,
`has $.y = $!nope`, `:$!nope` in the signature of an ordinary method, an
attribute in a `try` block, in a `my method` or in an `augment`, and a parent
or trusted type that is declared further down (#24056).
