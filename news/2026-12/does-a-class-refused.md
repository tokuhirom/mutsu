# `does` a class is refused at compile time

`class B does List { }` and `role B does Cool { }` were accepted, and other
classes after `does` were refused only when the declaration ran. Now a class
after `does` is an `X::Composition::NotComposable` before the program starts,
as in rakudo.
