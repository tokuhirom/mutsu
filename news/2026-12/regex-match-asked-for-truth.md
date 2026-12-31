# A regex match asked only for its truth no longer builds the match

`if $!s ~~ /b/ { … }`, `so $s ~~ /b/` or `$s !~~ /b/` in a method or sub that
reads neither `$/` nor a capture (`$0`, `$<x>`) now runs in the compiled body
and answers only whether the pattern matched. The Match object, `$/` and the
capture variables were built to be dropped with the frame, which cost several
times what scanning a short string does.
