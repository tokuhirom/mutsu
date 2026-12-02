# A method augmented onto `Any` no longer hijacks a built-in's own method

`augment class Any { method key() { ... } }` took `.key` away from every Pair. In the same
way, an augmented `Any.chars` replaced `Str.chars` and the `chars` every number inherits
from `Cool`. Rakudo looks the method up along the receiver's MRO, where `Pair` (or `Str`,
or `Cool`) declares it first, so the augmented method is reached only by types that have no
such declaration of their own.

mutsu's built-in methods are rows of a native table, not entries in the user method
registry. The ranking that decides whether a user method takes a call from a built-in row
already let the built-in win over an augmented `multi` declared above it. A plain method
skipped that check. It now applies to both, and `.^find_method` follows the same rule: it
answers with the built-in class's method when a built-in below the augmented level declares
one.
