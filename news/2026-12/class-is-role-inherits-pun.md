# `class C is R` inherits from the role's pun

When the parent in `class C is R` is a plain role, mutsu now puns the role and makes the pun class the parent, as rakudo does. Before, mutsu composed `R` straight into `C`. That put the role's attributes into `C`'s own attribute list, so a class that declared `has $.x` again, where the role already declared `$.x`, died with `X::Comp::Trait::Duplicate`. Now the pun and `C` each own their slot. `C`'s methods override the pun's and reach them with `callsame`. `C ~~ R`, `.^parents` and `.^mro` match rakudo. A role that is `is hidden`, or a parent named with `hides R`, hides the pun.

This unblocks loading Godot::Fun and Powerline::Prompt. Godot::Fun's test files now pass. Powerline::Prompt now fails only on its missing `Git::Simple` dependency, which rakudo fails on too.

A parameterized parent (`is R[Int]`) still composes the role. Plain roles still have two pun representations, `R.^pun`/`R.new` and the pun class that `R.m` and `is R` use. Unifying them is #20789.
