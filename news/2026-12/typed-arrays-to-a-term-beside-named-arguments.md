# Typed arrays and hashes given to a `\x` are bound faster

A routine with a sigilless parameter and named ones (`sub inserts(\haystack, $needle, :&cmp)`) now takes a typed array or hash (`has Int @!keys`), and a call through a `{*}` proto, on the same short path as an untyped one.
