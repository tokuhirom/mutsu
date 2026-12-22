# A feed into a variable answers a list

`source ==> @sink` appends the source's `.list` and answers that list, as in Rakudo: a fed `Seq` stays readable after the append, so `(1, 2).map(* + 1) ==> @x ==> @y` fills both arrays, and `5 ==> @x` answers `(5,)`.
