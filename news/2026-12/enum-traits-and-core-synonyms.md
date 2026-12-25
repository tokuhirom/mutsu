# Traits of nameless enums, setting roles on enums, and multis on core synonyms

`enum :: is mine <a b>` and `enum :: does Role <a b>` parse, and their traits
and roles apply. An enum can compose a role of the setting
(`enum E does Positional <a b>`); a class or an unknown name after `does`
throws `X::Composition::NotComposable` or `X::InvalidType`.

An unknown `is` trait of an enum or a subset stops the compilation, also in
code that never runs. `subset S of Int is DEPRECATED` is accepted (#23411).

`constant &size = &abs; multi sub size(Str $s) {...}` adds the candidate to
the core routine instead of throwing a redeclaration error, and a synonym
declared in a block takes a `multi` of the same block (#24012).

`.nl-in` of a file handle answers the value it was given: `$["x"]` stays an
array, and a list keeps its order (#23513).
