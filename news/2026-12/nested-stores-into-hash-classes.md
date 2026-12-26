# Nested stores into instances of classes that `is Hash` or `is Array`

`%k<a>{3} = 1` with an instance of `class K is Hash[Int, Int]` in `%k<a>` filed
the value under the string `"3"`, so `%k<a>{3}` did not find it. It is the store
of `$k{3} = 1` now, at any depth: the key is an `Int`, and the types of the key
and of the value are checked. The same goes for an object hash in an element,
whose key type was not checked, and for a class that `is Array[Int]`, whose gaps
now hold `(Int)`.
