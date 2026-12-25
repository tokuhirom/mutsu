# An impossible attribute default is refused after a `use` too

`class A { has Int:D $.a = Int }` throws `X::TypeCheck::Attribute::Default` when
the class is declared. In a file that imports a module it was only refused when
an object was made, with another exception.
