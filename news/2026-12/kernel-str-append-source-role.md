# `$s ~= $sep` in a loop runs in a loop kernel again

ADR-22513's `Str` value lanes (#22529) sorted every `Str` local a loop reads
into an append target, an append source or a value lane. An append source was
recognised only when its read came right before the append, but `~=` puts a
read-only check between them, so the `$sep` of `$s ~= $sep` became a value
lane, which no append accepts, and the whole loop declined its kernel. The
`string-concat-mixed` loop fell back to the interpreter: ~14.9M -> ~45.8M
instructions under callgrind. The read is now found past that check, and the
loop runs as one kernel again.
