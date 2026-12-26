# Native attribute defaults and more positions of compile-time errors

`has str $.a = 1` refused the default. As in Rakudo, a number, a `Bool` or a
version written as the default of a `str` attribute is now stored as its string.

A default that a native attribute cannot hold (`has int $.a = "x"`) is reported
in Rakudo's words, "This type cannot unbox to a native integer: P6opaque, Str",
at the name of the class. A role may declare such a default; the class that does
the role is refused. A type object as the default is refused only when an object
is built.

An unknown type inside a declaring signature (`my ($a, Foo $x)`) is reported as
a parameter's, "Invalid typename 'Foo' in parameter declaration.", and "Missing
initializer on constant declaration" points behind what was declared.
