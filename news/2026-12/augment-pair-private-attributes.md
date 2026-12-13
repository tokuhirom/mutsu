# An `augment class Pair` method reads `$!key` and `$!value`

A method added to `Pair` with `augment class Pair` died with "Cannot look up
attributes in a Pair type object" when it read `$!key` or `$!value` on a
pair. A built-in Pair keeps both in the value itself, not in an attribute map;
the attribute read now takes them from there. Duo's `Pair.Duo` passes.
