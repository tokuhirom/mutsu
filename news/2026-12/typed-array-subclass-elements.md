# A class that is Array[Int] checks its elements

An instance of `class A is Array[Int] { }` stored anything: `$a[0] = "x"`, `$a.push("x")` and `A.new(1, "x")` all passed. Its elements now live in an `Array[Int]`, so these die with X::TypeCheck::Assignment, a gap reads as `(Int)`, and the instance matches `Array[Int]` and `Positional[Int]` and binds to an `Int @a` parameter. The same goes for `is Hash[Int]` and `Associative[Int]`. A bind to a `*-1` index names the class it was tried on (`Cannot bind to A slice`). (#23265)
