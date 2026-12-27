# `[R+=]` assigns, and other operator fixes

- `5 [R+=] $x` left `$x` alone. It adds to `$x`, like `5 R+= $x`.
- `5 R+= $x R+= $y` goes from left to right.
- `* R= $x` and `* [R+=] $x` make a WhateverCode, and `[~~]` and `![~~]` take a
  `*` operand the way `~~` does.
- `5 R,= @a` is a compile error, as in Rakudo.
- An operator on an instance of a subclass of `Num`, `Int` or `Rat` with a
  `Bridge` of its own computes with what that method answers in the cases where
  Rakudo's does.
- An adverb of `split` that holds an object is on or off as its `Bool` says.
