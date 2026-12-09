# `COERCE` is `Str`'s row, as in Rakudo

`.COERCE` is answered by a row of `Str` instead of a by-name check at the
head of the method dispatcher. A class inheriting `Str` still coerces
through it. A class inheriting `Int`, `Num` or another scalar type no longer
answers `.COERCE` (Rakudo declares none for them), while its call-syntax
coercion `CI(4)` still builds one. `Str.COERCE('x')` now works
(ADR-11276 §9.226, #20611).
