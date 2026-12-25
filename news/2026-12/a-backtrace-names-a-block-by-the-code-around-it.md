# A backtrace names a block by the code around it

With `sub f(&c) { c() }; sub g { f { die "x" } }`, the text of the backtrace had a line for `f`, the
routine that was only handed the block. Rakudo names a block by the nearest running code that encloses
it in the source and goes on below that, so the text is `in sub g`, then `in block <unit>`. mutsu does
the same now, in the text of an uncaught error and in `.backtrace.Str`, for blocks of subs, methods,
modules and `EVAL`ed code; a block written in
another block is listed as `in block`, and one whose surroundings are not running is listed as itself
(#23911). `.backtrace.list` still has every frame.
