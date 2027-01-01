# A regex match asked only for its truth no longer builds the match

`if $!s ~~ /b/ { … }`, `so $s ~~ /b/` or `$s !~~ /b/` in a method or sub that
reads neither `$/` nor a capture (`$0`, `$<x>`) now runs in the compiled body
and answers only whether the pattern matched. The Match object, `$/` and the
capture variables were built to be dropped with the frame, which cost several
times what scanning a short string does.

A match whose captures the routine does read, as in
`if $s ~~ /(\d+)/ { +$0 }`, now stays inside the specialized body too: the
body keeps the Match in a slot of its own, and `$/`, `$0`, `$<name>`, `"$0"`,
`~$0` and `+$0` read it from there. When the body has to hand over to the
ordinary frame, the kept Match is filed as that frame's `$/` first.

`$/` in such a body is `Nil` until the routine's first match.
