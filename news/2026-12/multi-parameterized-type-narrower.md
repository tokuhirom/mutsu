# `Array[Int]` is narrower than `Array` in multi dispatch

With `multi p(Array $a)` and `multi p(Array[Int] $a)`, a call with an `Int`
array took whichever candidate was declared first, and the same pair of multi
methods was reported as ambiguous. A type with arguments is now narrower than its
bare name, and `R[Int]` than `R[Cool]`, for subs and methods alike (#23085).
