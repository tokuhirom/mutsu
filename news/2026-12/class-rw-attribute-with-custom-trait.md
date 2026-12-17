# A public attribute with a custom trait in an `is rw` class is rw

In `class C is rw { has $.x is keep }`, the Attribute object a custom trait
handler received (and `^attributes` serves back) reported `.rw` False, because
it was built from the declaration's own `is rw` only. Red keeps those objects
as its columns, so `model X is rw { has Int $.int is column }` refused every
assignment (`$x.int = 42` died "Cannot modify an immutable value"). The object
now carries the class's rw too; Red's `t/001-tdd.rakutest` passes (#22512).
