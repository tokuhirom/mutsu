# Native lexicals under BEGIN, and GLOBAL:: names behind a lexical class

A `BEGIN` reads a native lexical as `0`, `0e0` or `""` instead of a type
object, which also died when the variable stood in a block. What it stores
there is gone at run time, as in Rakudo.

`GLOBAL::Name`, `OUR::Name` and `GLOBAL::<Name>` name the package's class where
a `my class Name` hides it, in expressions, declarations and signatures. An
attribute typed `Array[Name]` takes the lexical class as its element type.

A role parameterized with a value shows the value's type: `R[4].new.^name` is
`R[Int]`. `.^parents` lists a role that a class inherits with `is`.
