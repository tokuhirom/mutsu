# Classes in a role's body inherit from each other

In `role R[$k] { my class C { method m { $k } }; my class D is C { } }` the
declaration of `R` died with "'R::D' cannot inherit from 'C' because it is
unknown", and with a type parameter `D` lost the methods of `C`. A class, role
or subset that is built on another one of the body now waits for the
composition with it, as the ones that read a parameter do (#25884).

A type parameter (`role P[::T] { method t { T.^name } }`) is no longer taken
for a use of a `class T` further down in the file.
