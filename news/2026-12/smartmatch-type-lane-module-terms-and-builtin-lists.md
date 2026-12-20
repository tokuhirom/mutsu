# `~~` against a module's imported type names takes the type lane

A module routine that smartmatches against a type name its own compunit
imported (`$v ~~ CArray[num64]` in `Math::DistanceFunctions::Native`, whose
`use NativeCall` brings in `CArray`) never took the `~~` type lane while an
importer ran it: the lane read the term only from the term table and `env`,
where the importer's frame does not have it, so every such match ran the whole
smartmatch protocol with the topic swap and RHS evaluation, about 5k
instructions each. Find-clusters' `euclidean-distance` makes thirteen of them
per call. The lane now also asks the read-only stores `GetGlobal` asks next
(package-scope and unit lexicals, in the same order).

A built-in `Array` or `List` matched against a class a program or module
registered (`@a ~~ CArray`, `@a ~~ CArray[num64]`, `@a ~~ MyClass:D`) is now
answered `False` by the lane when the class has no `ACCEPTS` and no class
configures a `type_check`: a built-in list is an instance of no registered
class.
