# Calls with a typed named array or hash are faster

Passing an `Array[Int]` to `sub f(Int :@x)`, or a typed hash to `Int :%x`, no
longer takes the general argument binder when the element types are the same.
Nor does passing a native array to a method that declares `int @x`.
