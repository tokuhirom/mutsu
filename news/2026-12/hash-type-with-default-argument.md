# `Hash[Int,Str,Any]` keeps its third type argument

The third argument of a parameterized `Hash` is the type a missing key answers:
`Hash[Int,Str,Any].new<a>` is `(Any)`. It is part of the type's name and of type
checks, so `Hash[Int,Str,Any]` and `Hash[Int,Str]` are two types. mutsu dropped it.
`Hash[Int,Str()]` is named `Hash[Int]` now, as its key type is that of a plain hash.

`Hash[Int,Int].new("a" => 1)` checks the keys it is given, and keeps `1` and `"1"`
apart where the key type takes both. `.^roles` of a typed array or hash names its
parameterized roles, and `:local` leaves out those of the parent class.
