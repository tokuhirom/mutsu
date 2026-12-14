# An enum built from a lazy list gets its values

`enum Color (gen())`, where `gen` returns a lazy `Seq` such as `(^3).map({ ... })`, now gets a value for every element, as in rakudo. Before, the list was never iterated, so the enum had no values at all, and a module's importer read a bare value name as a plain string.
